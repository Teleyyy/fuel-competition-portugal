param(
    [Parameter(Mandatory = $true)][string]$InputPath
)

function New-InvalidPlanResult([object]$Mode, [string[]]$Errors) {
    [PSCustomObject]@{
        status = 'INVALID'
        mode = $Mode
        schema_errors = @($Errors)
        preflight_status = 'NOT_RUN'
        execution_ready = $false
        exposure_variation_assessment = 'NOT_ASSESSED'
        target_absorbed = $false
        pending_approvals = @()
        blockers = @('invalid_plan_contract')
    } | ConvertTo-Json -Depth 5
}

try {
    $plan = Get-Content -LiteralPath $InputPath -Raw -ErrorAction Stop | ConvertFrom-Json -ErrorAction Stop
} catch {
    New-InvalidPlanResult $null @("invalid_json:$($_.Exception.Message)")
    exit 0
}

$approvalFields = @('estimand','sample','exposure','model_specification','inference_design','material_exclusions','causal_interpretation')
$approvalStates = @('approved','proposed','open','blocked')
$modeStates = @('design-preflight','registered-execution')
$variationStates = @('static','time-varying','time_varying','mixed','unknown')
$propertyNames = @($plan.PSObject.Properties.Name)
$schemaErrors = @()

if ($plan.mode -notin $modeStates) { $schemaErrors += 'invalid_mode:expected_design-preflight_or_registered-execution' }
foreach ($name in @('exposure_time_variation','fixed_effects','approvals')) {
    if ($name -notin $propertyNames) { $schemaErrors += "missing_field:$name" }
}
if ('exposure_time_variation' -in $propertyNames -and $plan.exposure_time_variation -notin $variationStates) {
    $schemaErrors += 'invalid_exposure_time_variation'
}
if ('fixed_effects' -in $propertyNames) {
    if ($plan.fixed_effects -isnot [System.Array]) {
        $schemaErrors += 'invalid_fixed_effects:expected_array'
    } elseif (@($plan.fixed_effects | Where-Object { $_ -isnot [string] -or [string]::IsNullOrWhiteSpace([string]$_) }).Count) {
        $schemaErrors += 'invalid_fixed_effects:entries_must_be_nonempty_strings'
    }
}

$approvalsPresent = ('approvals' -in $propertyNames -and $null -ne $plan.approvals)
$approvalPropertyNames = if ($approvalsPresent) { @($plan.approvals.PSObject.Properties.Name) } else { @() }
foreach ($name in $approvalFields) {
    if ($name -notin $approvalPropertyNames) {
        $schemaErrors += "missing_approval:$name"
    } elseif ($plan.approvals.$name -notin $approvalStates) {
        $schemaErrors += "invalid_approval_state:$name"
    }
}

if ($plan.mode -eq 'registered-execution') {
    $registeredFields = @('outcome','outcome_transformation','formula','weights','treatment_coding','estimator','covariance','finite_sample_settings','software_environment','expected_outputs')
    foreach ($name in $registeredFields) {
        if ($name -notin $propertyNames) {
            $schemaErrors += "missing_registered_field:$name"
        } elseif ($name -eq 'expected_outputs') {
            if ($plan.$name -isnot [System.Array] -or @($plan.$name).Count -eq 0) { $schemaErrors += 'invalid_registered_field:expected_outputs' }
        } elseif ([string]::IsNullOrWhiteSpace([string]$plan.$name)) {
            $schemaErrors += "empty_registered_field:$name"
        }
    }
}

if ($schemaErrors.Count) {
    New-InvalidPlanResult $plan.mode $schemaErrors
    exit 0
}

$pending = @($approvalFields | Where-Object { $plan.approvals.$_ -ne 'approved' })
$absorbed = ($plan.exposure_time_variation -eq 'static' -and @($plan.fixed_effects) -contains 'station')
$variationAssessment = if ($plan.exposure_time_variation -eq 'unknown') { 'UNRESOLVED' } else { 'ASSESSED' }
$blockers = @()
if ($absorbed) { $blockers += 'target_absorbed_by_station_fe' }
if ($plan.mode -eq 'registered-execution' -and $pending.Count) { $blockers += 'missing_primary_approvals' }
if ($plan.mode -eq 'registered-execution' -and $variationAssessment -eq 'UNRESOLVED') { $blockers += 'unresolved_exposure_time_variation' }

$executionReady = ($plan.mode -eq 'registered-execution' -and $blockers.Count -eq 0 -and $pending.Count -eq 0)
$status = if ($blockers.Count) { 'BLOCKED' } elseif ($plan.mode -eq 'design-preflight') { 'PREFLIGHT_COMPLETE' } else { 'PASS' }
[PSCustomObject]@{
    status = $status
    mode = $plan.mode
    schema_errors = @()
    preflight_status = 'COMPLETE'
    execution_ready = $executionReady
    exposure_variation_assessment = $variationAssessment
    target_absorbed = $absorbed
    pending_approvals = $pending
    blockers = $blockers
} | ConvertTo-Json -Depth 5
