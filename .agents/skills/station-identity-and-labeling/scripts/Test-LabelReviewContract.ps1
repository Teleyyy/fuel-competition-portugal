param(
    [Parameter(Mandatory = $true)][string]$InputPath
)

$rows = @(Import-Csv -LiteralPath $InputPath)
$required = @('record_id','label_field','proposed_value','evidence_status','alternative_values','review_status','evidence_ref','valid_from','valid_to','confidence_kind')
$headers = if ($rows.Count) { @($rows[0].PSObject.Properties.Name) } else { @() }
$missingHeaders = @($required | Where-Object { $_ -notin $headers })
$allowedEvidence = @('supported','conflicting','insufficient','not_applicable','needs_review')
$allowedReview = @('auto_confirmed','needs_review','reviewed')
$rowErrors = @()
$parsedIntervals = @()

foreach ($row in $rows) {
    $rowId = if ([string]::IsNullOrWhiteSpace($row.record_id)) { '<missing-record-id>' } else { $row.record_id }
    if ([string]::IsNullOrWhiteSpace($row.record_id)) { $rowErrors += "${rowId}:missing_record_id" }
    if ([string]::IsNullOrWhiteSpace($row.label_field)) { $rowErrors += "${rowId}:missing_label_field" }
    if ($row.evidence_status -notin $allowedEvidence) { $rowErrors += "${rowId}:invalid_evidence_status" }
    if ($row.review_status -notin $allowedReview) { $rowErrors += "${rowId}:invalid_review_status" }
    if ($row.confidence_kind -eq 'numeric_uncalibrated') { $rowErrors += "${rowId}:uncalibrated_numeric_confidence" }

    if ($row.evidence_status -eq 'supported' -and [string]::IsNullOrWhiteSpace($row.evidence_ref)) {
        $rowErrors += "${rowId}:supported_label_missing_evidence_ref"
    }
    if ($row.review_status -eq 'auto_confirmed') {
        if ([string]::IsNullOrWhiteSpace($row.proposed_value)) { $rowErrors += "${rowId}:auto_confirmed_missing_value" }
        if ($row.evidence_status -ne 'supported') { $rowErrors += "${rowId}:auto_confirmed_without_supported_evidence" }
        if ([string]::IsNullOrWhiteSpace($row.evidence_ref)) { $rowErrors += "${rowId}:auto_confirmed_missing_evidence_ref" }
    }

    $from = [datetime]::MinValue
    $to = [datetime]::MaxValue
    $fromOk = $true
    $toOk = $true
    if (-not [string]::IsNullOrWhiteSpace($row.valid_from)) {
        $fromOk = [datetime]::TryParse([string]$row.valid_from, [Globalization.CultureInfo]::InvariantCulture, [Globalization.DateTimeStyles]::None, [ref]$from)
        if (-not $fromOk) { $rowErrors += "${rowId}:invalid_valid_from" }
    }
    if (-not [string]::IsNullOrWhiteSpace($row.valid_to)) {
        $toOk = [datetime]::TryParse([string]$row.valid_to, [Globalization.CultureInfo]::InvariantCulture, [Globalization.DateTimeStyles]::None, [ref]$to)
        if (-not $toOk) { $rowErrors += "${rowId}:invalid_valid_to" }
    }
    if ($fromOk -and $toOk -and $from -gt $to) { $rowErrors += "${rowId}:invalid_interval" }
    if ($fromOk -and $toOk) {
        $parsedIntervals += [PSCustomObject]@{ record_id=$row.record_id; label_field=$row.label_field; valid_from=$from; valid_to=$to }
    }
}

$groups = $parsedIntervals | Group-Object record_id,label_field
foreach ($group in $groups) {
    $dated = @($group.Group | Sort-Object valid_from)
    for ($i=1; $i -lt $dated.Count; $i++) {
        if ($dated[$i].valid_from -le $dated[$i-1].valid_to) { $rowErrors += "$($group.Name):overlapping_intervals" }
    }
}

$status = if ($missingHeaders.Count -gt 0 -or $rows.Count -eq 0) { 'INVALID' } elseif ($rowErrors.Count -gt 0) { 'BLOCKED' } else { 'PASS' }
[PSCustomObject]@{
    status = $status
    row_count = $rows.Count
    missing_headers = $missingHeaders
    errors = @($rowErrors | Sort-Object -Unique)
    unresolved_count = @($rows | Where-Object review_status -eq 'needs_review').Count
} | ConvertTo-Json -Depth 4
