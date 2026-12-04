param(
    [string]$PilotPath = 'legacy_intake/Docs/panel_Q2_2026.csv',
    [string]$MetadataPath = 'legacy_intake/Docs/Stations_Fuels.xlsx'
)

$pilotResolved = (Resolve-Path -LiteralPath $PilotPath).Path
$metadataResolved = (Resolve-Path -LiteralPath $MetadataPath).Path

if (-not ('PilotFirstColumnScanner' -as [type])) {
    Add-Type -TypeDefinition @'
using System;
using System.Collections.Generic;
using System.IO;

public sealed class PilotScanResult {
    public long RowCount { get; set; }
    public HashSet<string> Ids { get; set; }
}

public static class PilotFirstColumnScanner {
    public static PilotScanResult Scan(string path) {
        var ids = new HashSet<string>(StringComparer.Ordinal);
        long rows = 0;
        using (var reader = new StreamReader(path)) {
            var header = reader.ReadLine();
            if (header != "StationId,Date,FuelId,Price,PriceLastUpdated") {
                throw new InvalidDataException("Unexpected pilot header: " + header);
            }
            string line;
            while ((line = reader.ReadLine()) != null) {
                if (line.Length == 0) continue;
                int comma = line.IndexOf(',');
                if (comma <= 0) throw new InvalidDataException("Malformed pilot row at data row " + (rows + 1));
                ids.Add(line.Substring(0, comma));
                rows++;
            }
        }
        return new PilotScanResult { RowCount = rows, Ids = ids };
    }
}
'@
}

$scan = [PilotFirstColumnScanner]::Scan($pilotResolved)
$priceIds = $scan.Ids
$rowCount = $scan.RowCount

Add-Type -AssemblyName System.IO.Compression.FileSystem
$zip = [System.IO.Compression.ZipFile]::OpenRead($metadataResolved)
try {
    function Read-ZipXml([string]$name) {
        $entry = $zip.GetEntry($name)
        if (-not $entry) { throw "Missing XLSX entry $name" }
        $streamReader = [System.IO.StreamReader]::new($entry.Open())
        try { return [xml]$streamReader.ReadToEnd() } finally { $streamReader.Dispose() }
    }

    $workbook = Read-ZipXml 'xl/workbook.xml'
    $relationships = Read-ZipXml 'xl/_rels/workbook.xml.rels'
    $relationshipMap = @{}
    foreach ($relationship in $relationships.Relationships.Relationship) { $relationshipMap[[string]$relationship.Id] = [string]$relationship.Target }
    $stationSheet = @($workbook.workbook.sheets.sheet | Where-Object name -eq 'Stations')
    if ($stationSheet.Count -ne 1) { throw 'Expected exactly one Stations worksheet' }
    $relationshipId = $stationSheet[0].GetAttribute('id','http://schemas.openxmlformats.org/officeDocument/2006/relationships')
    $target = $relationshipMap[$relationshipId]
    if ($target -notmatch '^xl/') { $target = 'xl/' + $target.TrimStart('/') }
    $sheet = Read-ZipXml $target

    $shared = @()
    if ($zip.GetEntry('xl/sharedStrings.xml')) {
        $sharedXml = Read-ZipXml 'xl/sharedStrings.xml'
        $shared = @($sharedXml.sst.si | ForEach-Object { if ($_.t) { [string]$_.t } else { ($_.r | ForEach-Object { $_.t }) -join '' } })
    }

    $metadataIds = [System.Collections.Generic.HashSet[string]]::new([System.StringComparer]::Ordinal)
    foreach ($row in @($sheet.worksheet.sheetData.row | Select-Object -Skip 1)) {
        $cell = @($row.c | Where-Object { $_.r -match '^A\d+$' } | Select-Object -First 1)
        if (-not $cell) { continue }
        $value = [string]$cell[0].v
        if ($cell[0].t -eq 's') { $value = $shared[[int]$value] }
        if ($value) { [void]$metadataIds.Add($value) }
    }
} finally {
    $zip.Dispose()
}

$priceOnly = @($priceIds | Where-Object { -not $metadataIds.Contains($_) } | Sort-Object)
$metadataOnly = @($metadataIds | Where-Object { -not $priceIds.Contains($_) } | Sort-Object)
$intersection = @($priceIds | Where-Object { $metadataIds.Contains($_) })

[PSCustomObject]@{
    pilot_path = $pilotResolved
    pilot_sha256 = (Get-FileHash -LiteralPath $pilotResolved -Algorithm SHA256).Hash
    pilot_rows = $rowCount
    q2_price_station_ids = $priceIds.Count
    metadata_path = $metadataResolved
    metadata_sha256 = (Get-FileHash -LiteralPath $metadataResolved -Algorithm SHA256).Hash
    metadata_station_ids = $metadataIds.Count
    intersection_station_ids = $intersection.Count
    price_ids_absent_from_metadata = $priceOnly.Count
    metadata_ids_absent_from_q2_prices = $metadataOnly.Count
    price_only_ids = $priceOnly
    metadata_only_ids = $metadataOnly
} | ConvertTo-Json -Depth 4
