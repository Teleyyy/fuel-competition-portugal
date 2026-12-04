param(
    [Parameter(Mandatory = $true)][string]$InputPath
)

$rows = @(Import-Csv -LiteralPath $InputPath)
$required = @('severity','affected_artifact_claim','evidence','why_it_matters','responsible_domain','proposed_repair','acceptance_test','status')
$headers = if ($rows.Count) { @($rows[0].PSObject.Properties.Name) } else { @() }
$missingHeaders = @($required | Where-Object { $_ -notin $headers })
$allowedSeverity = @('critical','major','minor')
$allowedDomains = @('research-data-governance','station-identity-and-labeling','spatial-competition-measurement','applied-econometrics')
$errors = @()

foreach ($row in $rows) {
    foreach ($field in $required) { if (-not [string]$row.$field) { $errors += "blank:$field" } }
    if ($row.severity -notin $allowedSeverity) { $errors += "invalid_severity:$($row.severity)" }
    if ($row.responsible_domain -notin $allowedDomains) { $errors += "invalid_domain:$($row.responsible_domain)" }
}

[PSCustomObject]@{
    status = if ($missingHeaders.Count -eq 0 -and $errors.Count -eq 0) { 'PASS' } else { 'BLOCKED' }
    finding_count = $rows.Count
    missing_headers = $missingHeaders
    errors = $errors
} | ConvertTo-Json -Depth 4
