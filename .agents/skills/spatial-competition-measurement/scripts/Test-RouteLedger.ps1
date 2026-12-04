param(
    [Parameter(Mandatory = $true)][string]$InputPath
)

function Test-FiniteNonnegativeNumber([string]$Text) {
    if ([string]::IsNullOrWhiteSpace($Text)) { return $false }
    $value = 0.0
    $parsed = [double]::TryParse($Text, [Globalization.NumberStyles]::Float, [Globalization.CultureInfo]::InvariantCulture, [ref]$value)
    return ($parsed -and -not [double]::IsNaN($value) -and -not [double]::IsInfinity($value) -and $value -ge 0)
}

$rows = @(Import-Csv -LiteralPath $InputPath)
$required = @('from_id','to_id','status','duration_seconds','distance_meters','fallback_used','graph_hash','profile_hash')
$headers = if ($rows.Count) { @($rows[0].PSObject.Properties.Name) } else { @() }
$missingHeaders = @($required | Where-Object { $_ -notin $headers })
$allowed = @('routed','unreachable','fallback','unresolved')
$errors = @()
$seen = @{}

foreach ($row in $rows) {
    $from = [string]$row.from_id
    $to = [string]$row.to_id
    $key = "$from|$to"
    if ([string]::IsNullOrWhiteSpace($from)) { $errors += "${key}:missing_from_id" }
    if ([string]::IsNullOrWhiteSpace($to)) { $errors += "${key}:missing_to_id" }
    if ($seen.ContainsKey($key)) { $errors += "${key}:duplicate_pair" } else { $seen[$key] = $true }
    if ($row.status -notin $allowed) { $errors += "${key}:invalid_status" }
    if ([string]::IsNullOrWhiteSpace($row.graph_hash) -or [string]::IsNullOrWhiteSpace($row.profile_hash)) { $errors += "${key}:missing_provenance" }
    if ($row.fallback_used -notin @('true','false')) { $errors += "${key}:invalid_fallback_flag" }

    $durationPresent = -not [string]::IsNullOrWhiteSpace($row.duration_seconds)
    $distancePresent = -not [string]::IsNullOrWhiteSpace($row.distance_meters)
    $durationValid = Test-FiniteNonnegativeNumber $row.duration_seconds
    $distanceValid = Test-FiniteNonnegativeNumber $row.distance_meters

    if ($row.status -in @('routed','fallback')) {
        if (-not $durationPresent -or -not $durationValid) { $errors += "${key}:invalid_duration_seconds" }
        if (-not $distancePresent -or -not $distanceValid) { $errors += "${key}:invalid_distance_meters" }
    }
    if ($row.status -eq 'routed' -and $row.fallback_used -ne 'false') { $errors += "${key}:invalid_routed_state" }
    if ($row.status -eq 'fallback' -and $row.fallback_used -ne 'true') { $errors += "${key}:fallback_not_flagged" }
    if ($row.status -in @('unreachable','unresolved')) {
        if ($durationPresent -or $distancePresent) { $errors += "${key}:nonroute_state_has_route_values" }
        if ($row.fallback_used -ne 'false') { $errors += "${key}:nonroute_state_has_fallback_flag" }
    }
}

$status = if ($missingHeaders.Count -gt 0 -or $rows.Count -eq 0) { 'INVALID' } elseif ($errors.Count -gt 0) { 'BLOCKED' } else { 'PASS' }
[PSCustomObject]@{
    status = $status
    row_count = $rows.Count
    missing_headers = $missingHeaders
    errors = @($errors | Sort-Object -Unique)
    units = [PSCustomObject]@{ duration='seconds'; distance='meters' }
    status_counts = @($rows | Group-Object status | ForEach-Object { [PSCustomObject]@{status=$_.Name;count=$_.Count} })
} | ConvertTo-Json -Depth 5
