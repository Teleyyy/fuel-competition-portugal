param(
    [Parameter(Mandatory = $true)][string]$InputPath
)

function New-InvalidResult([string[]]$Errors) {
    [PSCustomObject]@{
        status = 'INVALID'
        schema_errors = @($Errors)
        checks = [PSCustomObject]@{
            hash_preserved = $false
            rows_reconciled = $false
            left_antijoin_reported = $false
            right_antijoin_reported = $false
            join_cardinality_ok = $false
        }
        blocking_checks = @('invalid_contract')
        duplicate_key_count = $null
        left_only = $null
        right_only = $null
    } | ConvertTo-Json -Depth 5
}

try {
    $contract = Get-Content -LiteralPath $InputPath -Raw -ErrorAction Stop | ConvertFrom-Json -ErrorAction Stop
} catch {
    New-InvalidResult @("invalid_json:$($_.Exception.Message)")
    exit 0
}

$required = @(
    'hash_before','hash_after','source_rows','accepted_rows','rejected_rows',
    'duplicate_key_count','allowed_right_key_multiplicity','actual_right_key_multiplicity',
    'left_only','right_only'
)
$propertyNames = @($contract.PSObject.Properties.Name)
$schemaErrors = @()
foreach ($name in $required) {
    if ($name -notin $propertyNames) { $schemaErrors += "missing_field:$name" }
}

foreach ($name in @('hash_before','hash_after')) {
    if ($name -in $propertyNames -and [string]::IsNullOrWhiteSpace([string]$contract.$name)) {
        $schemaErrors += "empty_field:$name"
    }
}

$values = @{}
$integerFields = @(
    'source_rows','accepted_rows','rejected_rows','duplicate_key_count',
    'allowed_right_key_multiplicity','actual_right_key_multiplicity','left_only','right_only'
)
foreach ($name in $integerFields) {
    if ($name -notin $propertyNames) { continue }
    $parsed = 0L
    $text = [string]$contract.$name
    if ([string]::IsNullOrWhiteSpace($text) -or -not [long]::TryParse($text, [Globalization.NumberStyles]::Integer, [Globalization.CultureInfo]::InvariantCulture, [ref]$parsed)) {
        $schemaErrors += "invalid_nonnegative_integer:$name"
    } elseif ($parsed -lt 0) {
        $schemaErrors += "negative_count:$name"
    } else {
        $values[$name] = $parsed
    }
}

if ($values.ContainsKey('allowed_right_key_multiplicity') -and $values['allowed_right_key_multiplicity'] -lt 1) {
    $schemaErrors += 'invalid_allowed_right_key_multiplicity:must_be_at_least_one'
}
if ($values.ContainsKey('source_rows') -and $values.ContainsKey('left_only') -and $values['left_only'] -gt $values['source_rows']) {
    $schemaErrors += 'impossible_count:left_only_exceeds_source_rows'
}
if ($values.ContainsKey('source_rows') -and $values.ContainsKey('duplicate_key_count') -and $values['duplicate_key_count'] -gt $values['source_rows']) {
    $schemaErrors += 'impossible_count:duplicate_key_count_exceeds_source_rows'
}

if ($schemaErrors.Count) {
    New-InvalidResult $schemaErrors
    exit 0
}

$checks = [ordered]@{}
$checks.hash_preserved = ([string]$contract.hash_before -eq [string]$contract.hash_after)
$checks.rows_reconciled = ($values['source_rows'] -eq ($values['accepted_rows'] + $values['rejected_rows']))
$checks.left_antijoin_reported = $true
$checks.right_antijoin_reported = $true
$checks.join_cardinality_ok = ($values['actual_right_key_multiplicity'] -le $values['allowed_right_key_multiplicity'])

$blocking = @($checks.GetEnumerator() | Where-Object { -not $_.Value } | ForEach-Object Key)
[PSCustomObject]@{
    status = if ($blocking.Count -eq 0) { 'PASS' } else { 'BLOCKED' }
    schema_errors = @()
    checks = $checks
    blocking_checks = $blocking
    duplicate_key_count = $values['duplicate_key_count']
    left_only = $values['left_only']
    right_only = $values['right_only']
} | ConvertTo-Json -Depth 5
