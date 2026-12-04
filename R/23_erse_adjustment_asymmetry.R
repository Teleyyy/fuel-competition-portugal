# D-066 exploratory ERSE quotation-direction asymmetry extension. Run from repository root.

source("R/22_erse_adjustment_execution.R")

erse_asymmetry_cost_terms <- function(fuel) {
  paste0("change_", fuel, "_lag", 1:4)
}

erse_asymmetry_term_names <- function() {
  bands <- c("n_0_1000m", "n_1000_2500m", "n_2500_5000m")
  suffixes <- c(
    paste0("cost_positive_lag", 1:4),
    paste0("cost_negative_lag", 1:4),
    "tax_lag0",
    paste0("tax_lag", 1:3)
  )
  unlist(lapply(bands, function(band) paste0(band, "__", suffixes)))
}

erse_asymmetry_design_matrix <- function(x, fuel) {
  bands <- c("n_0_1000m", "n_1000_2500m", "n_2500_5000m")
  cost_terms <- erse_asymmetry_cost_terms(fuel)
  tax_terms <- c("weekly_specific_change_cents", paste0("tax_change_lag", 1:3))
  if (!all(c(bands, cost_terms, tax_terms) %in% names(x))) {
    stop("Asymmetry model data are missing registered regressors")
  }
  cost_cents <- 100 * as.matrix(x[, ..cost_terms])
  values <- cbind(pmax(cost_cents, 0), pmin(cost_cents, 0), as.matrix(x[, ..tax_terms]))
  colnames(values) <- c(
    paste0("cost_positive_lag", 1:4),
    paste0("cost_negative_lag", 1:4),
    "tax_lag0",
    paste0("tax_lag", 1:3)
  )
  out <- do.call(cbind, lapply(bands, function(band) x[[band]] * values))
  colnames(out) <- erse_asymmetry_term_names()
  storage.mode(out) <- "double"
  out
}

erse_asymmetry_restricted_design <- function(x, fuel) {
  symmetric <- erse_design_matrix(x, fuel)
  asymmetric <- erse_asymmetry_design_matrix(x, fuel)
  bands <- c("n_0_1000m", "n_1000_2500m", "n_2500_5000m")
  out <- matrix(NA_real_, nrow = nrow(x), ncol = 24L)
  colnames(out) <- colnames(symmetric)
  for (band in bands) {
    for (lag in 1:4) {
      symmetric_name <- paste0(band, "__cost_lag", lag)
      positive_name <- paste0(band, "__cost_positive_lag", lag)
      negative_name <- paste0(band, "__cost_negative_lag", lag)
      out[, symmetric_name] <- asymmetric[, positive_name] + asymmetric[, negative_name]
    }
    for (tax_name in c("tax_lag0", paste0("tax_lag", 1:3))) {
      out[, paste0(band, "__", tax_name)] <- asymmetric[, paste0(band, "__", tax_name)]
    }
  }
  storage.mode(out) <- "double"
  out
}

erse_asymmetry_fit_one <- function(x, fuel, bandwidth = 4L) {
  x <- data.table::copy(x)
  x[, week := as.Date(week)]
  required <- c(
    erse_key_columns(),
    "price_change_cents",
    c("n_0_1000m", "n_1000_2500m", "n_2500_5000m"),
    erse_asymmetry_cost_terms(fuel),
    "weekly_specific_change_cents",
    paste0("tax_change_lag", 1:3)
  )
  if (!all(required %in% names(x)) || anyNA(x[, ..required])) {
    stop("Asymmetry model data are incomplete")
  }
  erse_assert_unique(x, label = "asymmetry model input")
  design <- erse_asymmetry_design_matrix(x, fuel)
  term_names <- colnames(design)
  x[, (term_names) := as.data.table(design)]
  formula <- erse_formula(term_names)
  warnings <- character()
  fixest_fit <- withCallingHandlers(
    tryCatch(fixest::feols(formula, data = x, warn = FALSE), error = function(e) e),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  if (inherits(fixest_fit, "error")) {
    stop("Equivalent fixest fit failed: ", conditionMessage(fixest_fit))
  }
  selection <- erse_estimator_rows(fixest_fit, nrow(x))
  if (!startsWith(selection$status, "PARSED")) {
    stop("Could not recover equivalent fixest estimator rows")
  }
  estimator_x <- x[selection$kept]
  x_raw <- as.matrix(estimator_x[, ..term_names])
  fixed_effects <- list(estimator_x$research_site_id, estimator_x$week)
  x_within <- fixest::demean(x_raw, f = fixed_effects)
  y_within <- as.numeric(fixest::demean(estimator_x$price_change_cents, f = fixed_effects))
  rank <- qr(x_within)$rank
  if (rank != ncol(x_within)) {
    stop("Within matrix rank failure: ", rank, "/", ncol(x_within))
  }
  crossproduct <- crossprod(x_within)
  design_condition <- kappa(crossproduct, exact = TRUE)
  if (!is.finite(design_condition)) {
    stop("Within design condition number is non-finite")
  }
  ols <- stats::lm.fit(x_within, y_within)
  if (any(!is.finite(ols$coefficients)) || any(!is.finite(ols$residuals))) {
    stop("Within OLS returned non-finite values")
  }
  fixest_coef <- stats::coef(fixest_fit)
  if (!identical(names(ols$coefficients), names(fixest_coef))) {
    stop("Within/fixest coefficient term mismatch")
  }
  fixest_residual <- as.numeric(stats::resid(fixest_fit))
  if (length(fixest_residual) != length(ols$residuals)) {
    stop("Within/fixest residual length mismatch")
  }
  coefficient_gap <- max(abs(ols$coefficients - fixest_coef))
  residual_gap <- max(abs(ols$residuals - fixest_residual))
  if (!is.finite(coefficient_gap) || !is.finite(residual_gap) ||
      coefficient_gap > 1e-8 || residual_gap > 1e-8) {
    stop(
      "Within/fixest agreement failed: coefficient gap=", format(coefficient_gap),
      "; residual gap=", format(residual_gap)
    )
  }
  raw_hac <- erse_calendar_hac(x_within, ols$residuals, estimator_x$week, bandwidth)
  assessment <- erse_covariance_assessment(raw_hac$covariance)
  list(
    status = "PASS",
    fuel = as.character(fuel),
    formula = paste(deparse(formula), collapse = " "),
    input_n = nrow(x),
    estimator_n = nrow(estimator_x),
    selection = selection,
    input_keys = erse_key_table(x),
    estimator_keys = erse_key_table(estimator_x),
    design = x_raw,
    within_x = x_within,
    within_y = y_within,
    coefficients = ols$coefficients,
    residuals = ols$residuals,
    fixest_fit = fixest_fit,
    warnings = warnings,
    dropped_terms = fixest_fit$collin.var,
    agreement = data.table::data.table(
      coefficient_max_abs_gap = coefficient_gap,
      residual_max_abs_gap = residual_gap,
      fixest_nobs = stats::nobs(fixest_fit),
      within_rank = rank,
      terms = ncol(x_within),
      within_crossproduct_condition = design_condition
    ),
    hac = list(
      hac4 = list(
        bandwidth = bandwidth,
        hac = raw_hac,
        assessment = assessment,
        diagnostics = erse_hac_diagnostics(raw_hac, assessment, bandwidth),
        pair_counts = erse_hac_pair_counts(raw_hac, bandwidth)
      )
    )
  )
}

erse_asymmetry_contrasts <- function(result, covariance, family_size = 12L) {
  bands <- c("n_0_1000m", "n_1000_2500m", "n_2500_5000m")
  labels <- c("0–1 km", "1–2.5 km", "2.5–5 km")
  coefficient_names <- names(result$coefficients)
  pointwise_critical <- stats::qnorm(.975)
  simultaneous_critical <- stats::qnorm(1 - .05 / (2 * family_size))
  covariance_ok <- covariance$positive_definite
  rows <- list()
  add <- function(band, label, horizon, quantity, vector) {
    estimate <- sum(vector * result$coefficients)
    variance <- drop(t(vector) %*% covariance$raw %*% vector)
    status <- if (!covariance_ok) {
      "WITHHELD_HAC_COVARIANCE"
    } else if (!is.finite(variance) || variance <= 0) {
      "WITHHELD_CONTRAST_VARIANCE"
    } else {
      "CERTIFIED"
    }
    standard_error <- if (status == "CERTIFIED") sqrt(variance) else NA_real_
    simultaneous <- quantity == "asymmetry"
    rows[[length(rows) + 1L]] <<- data.table::data.table(
      fuel_id = result$fuel,
      band = label,
      horizon_weeks = horizon,
      quantity = quantity,
      estimate_cents_per_litre_per_neighbour = estimate,
      contrast_variance = variance,
      std_error = standard_error,
      pointwise_critical = pointwise_critical,
      ci_pointwise_low = if (status == "CERTIFIED") estimate - pointwise_critical * standard_error else NA_real_,
      ci_pointwise_high = if (status == "CERTIFIED") estimate + pointwise_critical * standard_error else NA_real_,
      simultaneous_family_size = if (simultaneous) family_size else NA_integer_,
      simultaneous_critical = if (simultaneous) simultaneous_critical else NA_real_,
      ci_simultaneous_low = if (status == "CERTIFIED" && simultaneous) estimate - simultaneous_critical * standard_error else NA_real_,
      ci_simultaneous_high = if (status == "CERTIFIED" && simultaneous) estimate + simultaneous_critical * standard_error else NA_real_,
      inference_status = status
    )
  }
  for (index in seq_along(bands)) {
    for (horizon in c(1L, 4L)) {
      positive <- setNames(rep(0, length(coefficient_names)), coefficient_names)
      negative <- positive
      positive[paste0(bands[[index]], "__cost_positive_lag", seq_len(horizon))] <- 10
      negative[paste0(bands[[index]], "__cost_negative_lag", seq_len(horizon))] <- -10
      add(bands[[index]], labels[[index]], horizon, "R_plus", positive)
      add(bands[[index]], labels[[index]], horizon, "R_minus", negative)
      add(bands[[index]], labels[[index]], horizon, "asymmetry", positive + negative)
    }
  }
  data.table::rbindlist(rows)
}

erse_asymmetry_main_table <- function(contrasts) {
  keys <- c("fuel_id", "band", "horizon_weeks")
  units <- unique(contrasts[, ..keys])
  data.table::setorderv(units, keys)
  rows <- lapply(seq_len(nrow(units)), function(index) {
    row <- units[index]
    subset <- contrasts[
      fuel_id == row$fuel_id & band == row$band & horizon_weeks == row$horizon_weeks
    ]
    get_quantity <- function(target_quantity) subset[subset$quantity == target_quantity]
    plus <- get_quantity("R_plus")
    minus <- get_quantity("R_minus")
    asymmetry <- get_quantity("asymmetry")
    if (nrow(plus) != 1L || nrow(minus) != 1L || nrow(asymmetry) != 1L) {
      stop("Asymmetry table cannot identify all three registered quantities")
    }
    data.table::data.table(
      fuel_id = row$fuel_id,
      band = row$band,
      horizon_weeks = row$horizon_weeks,
      r_plus_estimate_cents_per_litre_per_neighbour = plus$estimate_cents_per_litre_per_neighbour,
      r_plus_std_error = plus$std_error,
      r_plus_ci_pointwise_low = plus$ci_pointwise_low,
      r_plus_ci_pointwise_high = plus$ci_pointwise_high,
      r_plus_status = plus$inference_status,
      r_minus_estimate_cents_per_litre_per_neighbour = minus$estimate_cents_per_litre_per_neighbour,
      r_minus_std_error = minus$std_error,
      r_minus_ci_pointwise_low = minus$ci_pointwise_low,
      r_minus_ci_pointwise_high = minus$ci_pointwise_high,
      r_minus_status = minus$inference_status,
      asymmetry_estimate_cents_per_litre_per_neighbour = asymmetry$estimate_cents_per_litre_per_neighbour,
      asymmetry_std_error = asymmetry$std_error,
      asymmetry_ci_pointwise_low = asymmetry$ci_pointwise_low,
      asymmetry_ci_pointwise_high = asymmetry$ci_pointwise_high,
      asymmetry_ci_bonferroni12_low = asymmetry$ci_simultaneous_low,
      asymmetry_ci_bonferroni12_high = asymmetry$ci_simultaneous_high,
      asymmetry_status = asymmetry$inference_status
    )
  })
  data.table::rbindlist(rows)
}

erse_asymmetry_sign_ledger <- function(panel, fuel) {
  cost_terms <- erse_asymmetry_cost_terms(fuel)
  data.table::rbindlist(lapply(cost_terms, function(term) {
    weekly <- unique(panel[, .(week, quotation_change = get(term))])
    if (data.table::uniqueN(weekly, by = "week") != nrow(weekly)) {
      stop("Quotation change is not unique within response week for ", term)
    }
    data.table::data.table(
      fuel_id = fuel,
      quotation_lag = term,
      sign = c("positive", "negative", "zero"),
      weeks = c(sum(weekly$quotation_change > 0), sum(weekly$quotation_change < 0), sum(weekly$quotation_change == 0))
    )
  }))
}

erse_asymmetry_parent_checks <- function(root, cfg) {
  manifest_path <- file.path(root, "outputs/erse_adjustment_execution_v1/execution_v1/manifest.json")
  parent_files <- unlist(cfg$reference_d065$artifact_sha256, use.names = TRUE)
  all_files <- c(
    "outputs/erse_adjustment_execution_v1/execution_v1/manifest.json" = cfg$reference_d065$execution_manifest_sha256,
    parent_files
  )
  paths <- file.path(root, names(all_files))
  if (!all(file.exists(paths))) stop("A registered D-065 reference artifact is absent")
  observed <- vapply(paths, erse_sha256, character(1))
  checks <- data.table::data.table(
    path = names(all_files),
    expected_sha256 = unname(all_files),
    observed_sha256 = unname(observed),
    status = ifelse(unname(all_files) == unname(observed), "PASS", "FAIL")
  )
  if (any(checks$status != "PASS")) stop("A D-065 reference artifact hash differs from registration")
  manifest <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)
  if (!identical(manifest$approval_decision, "D-065") || !identical(manifest$status, "COMPLETE")) {
    stop("D-065 reference manifest is not a completed D-065 execution")
  }
  ledger <- data.table::fread(file.path(root, "outputs/erse_adjustment_execution_v1/execution_v1/model_ledger.csv"))
  primary <- ledger[variant == "primary"]
  if (nrow(primary) != 2L || !all(primary$fuel_id %in% c(2101L, 3201L)) ||
      any(primary$terms != 24L) || any(primary$within_rank != 24L)) {
    stop("D-065 primary reference ledger fails the registered 24-term/rank contract")
  }
  list(checks = checks, ledger = primary)
}

run_erse_adjustment_asymmetry_v1 <- function(overwrite = FALSE) {
  required <- erse_required_packages()
  absent <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent)) stop("Missing required packages: ", paste(absent, collapse = ", "))
  library(data.table)
  root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  config_path <- file.path(root, "analysis/erse_adjustment_asymmetry_v1.json")
  code_path <- file.path(root, "R/23_erse_adjustment_asymmetry.R")
  test_path <- file.path(root, "tests/test_erse_adjustment_asymmetry.R")
  hac_path <- file.path(root, "R/erse_calendar_hac.R")
  hac_test_path <- file.path(root, "tests/test_erse_calendar_hac.R")
  cfg <- jsonlite::read_json(config_path, simplifyVector = FALSE)
  if (!identical(cfg$analysis_id, "erse_adjustment_asymmetry_v1") ||
      !identical(cfg$approval_decision, "D-066") || !grepl("^REGISTERED", cfg$status)) {
    stop("D-066 registered configuration is not active")
  }
  source(hac_path)
  input_paths <- names(cfg$input_sha256)
  input_files <- setNames(file.path(root, input_paths), input_paths)
  if (!all(file.exists(input_files))) stop("A registered frozen input is absent")
  input_hashes <- vapply(input_files, erse_sha256, character(1))
  names(input_hashes) <- input_paths
  if (!identical(unname(input_hashes), unname(unlist(cfg$input_sha256)))) {
    stop("Frozen input hash differs from registered configuration")
  }
  upstream_manifest <- jsonlite::read_json(
    file.path(root, "outputs/erse_fiscal_preflight_v1/manifest.json"),
    simplifyVector = FALSE
  )
  panel_path <- "outputs/erse_fiscal_preflight_v1/candidate_panel_with_tax_controls.parquet"
  if (!identical(input_hashes[[panel_path]], upstream_manifest$output_sha256$candidate_panel_with_tax_controls.parquet)) {
    stop("Frozen panel hash differs from upstream manifest")
  }
  output_dir <- file.path(root, "outputs/erse_adjustment_asymmetry_v1", "execution_v1")
  if (dir.exists(output_dir) && !overwrite) stop("Versioned output directory already exists: ", output_dir)
  if (dir.exists(output_dir) && overwrite) unlink(output_dir, recursive = TRUE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  file.copy(config_path, file.path(output_dir, basename(config_path)))
  file.copy(code_path, file.path(output_dir, basename(code_path)))
  file.copy(test_path, file.path(output_dir, basename(test_path)))
  file.copy(hac_path, file.path(output_dir, basename(hac_path)))
  file.copy(hac_test_path, file.path(output_dir, basename(hac_test_path)))
  parent <- erse_asymmetry_parent_checks(root, cfg)
  data.table::fwrite(parent$checks, file.path(output_dir, "d065_reference_hash_checks.csv"))
  data.table::fwrite(parent$ledger, file.path(output_dir, "d065_primary_reference_ledger.csv"))
  test_paths <- c(hac_calendar = hac_test_path, sign_and_restricted_symmetry = test_path)
  test_status <- data.table::rbindlist(lapply(names(test_paths), function(label) {
    result <- tryCatch({
      capture.output(sys.source(test_paths[[label]], envir = new.env(parent = globalenv())))
      data.table::data.table(test = label, status = "PASS", detail = "")
    }, error = function(e) data.table::data.table(test = label, status = "FAIL", detail = conditionMessage(e)))
    result
  }))
  data.table::fwrite(test_status, file.path(output_dir, "deterministic_test_status.csv"))
  if (any(test_status$status != "PASS")) stop("Deterministic pre-fit test failed")
  message("ERSE asymmetry: registered checks passed; loading frozen panel once.")
  panel <- data.table::as.data.table(arrow::read_parquet(input_files[[panel_path]]))
  panel[, `:=`(
    fuel_id = as.character(fuel_id),
    research_site_id = as.character(research_site_id),
    week = as.Date(week)
  )]
  erse_assert_unique(panel, label = "frozen ERSE panel")
  weeks <- panel[, .(weeks = uniqueN(week), rows = .N), by = fuel_id]
  expected_rows <- c("2101" = 288041L, "3201" = 297975L)
  if (!identical(sort(weeks$fuel_id), c("2101", "3201")) ||
      any(weeks$weeks != cfg$sample$expected_common_weeks) ||
      any(weeks$rows[match(names(expected_rows), weeks$fuel_id)] != expected_rows)) {
    stop("Frozen panel does not match D-066 primary row/week contract")
  }
  common_weeks <- as.Date(Reduce(intersect, lapply(split(panel$week, panel$fuel_id), unique)), origin = "1970-01-01")
  if (length(common_weeks) != cfg$sample$expected_common_weeks || any(as.POSIXlt(common_weeks)$wday != 1L)) {
    stop("Frozen panel lacks the registered shared Monday response calendar")
  }
  required_columns <- c(
    "price_change_cents", "n_0_1000m", "n_1000_2500m", "n_2500_5000m",
    unlist(lapply(c("2101", "3201"), erse_asymmetry_cost_terms)),
    "weekly_specific_change_cents", paste0("tax_change_lag", 1:3)
  )
  if (anyNA(panel[, ..required_columns])) stop("Frozen panel has missing registered outcome/regressor values")
  data.table::fwrite(weeks, file.path(output_dir, "input_week_row_ledger.csv"))
  data.table::fwrite(data.table::data.table(week = sort(common_weeks)), file.path(output_dir, "common_response_weeks.csv"))
  data.table::fwrite(data.table::data.table(
    check = c("outcome_unit", "quotation_unit", "tax_unit", "primary_common_weeks", "expected_terms"),
    value = c(
      "price_change_cents: cents/litre", "100 * change_<fuel>_lag: cents/litre",
      "weekly_specific_change_cents and lags: cents/litre", as.character(length(common_weeks)), "36"
    ),
    status = "PASS"
  ), file.path(output_dir, "unit_and_calendar_checks.csv"))
  sign_ledger <- data.table::rbindlist(lapply(c("2101", "3201"), function(fuel) {
    erse_asymmetry_sign_ledger(panel[fuel_id == fuel], fuel)
  }))
  data.table::fwrite(sign_ledger, file.path(output_dir, "quotation_sign_week_ledger.csv"))
  if (any(sign_ledger[sign %in% c("positive", "negative"), weeks] == 0L)) {
    stop("A registered quotation-lag direction has no observed weeks")
  }
  reference_keys <- lapply(c("2101", "3201"), function(fuel) {
    data.table::as.data.table(arrow::read_parquet(file.path(
      root,
      "outputs/erse_adjustment_execution_v1/execution_v1",
      paste0("input_keys_primary_fuel", fuel, ".parquet")
    )))
  })
  names(reference_keys) <- c("2101", "3201")
  prefit_keys <- data.table::rbindlist(lapply(c("2101", "3201"), function(fuel) {
    comparison <- erse_key_compare(reference_keys[[fuel]], panel[fuel_id == fuel])
    data.table::data.table(
      stage = "input_vs_d065_primary", fuel_id = fuel, exact = comparison$exact,
      reference_rows = comparison$reference_n, observed_rows = comparison$observed_n,
      reference_only_rows = nrow(comparison$reference_only), observed_only_rows = nrow(comparison$observed_only),
      reference_key_hash = comparison$reference_hash, observed_key_hash = comparison$observed_hash
    )
  }))
  data.table::fwrite(prefit_keys, file.path(output_dir, "key_comparison_ledger.csv"))
  if (!all(prefit_keys$exact)) stop("D-066 input keys differ from D-065 primary keys")
  message("ERSE asymmetry: input, signs and exact D-065 keys passed; fitting two full-sample models.")
  failures <- list()
  results <- list()
  model_ledger <- list()
  key_ledger <- list(prefit_keys)
  all_contrasts <- list()
  for (fuel in c("2101", "3201")) {
    candidate <- panel[fuel_id == fuel]
    fit <- tryCatch(erse_asymmetry_fit_one(candidate, fuel, 4L), error = function(e) e)
    if (inherits(fit, "error")) {
      failures[[length(failures) + 1L]] <- data.table::data.table(
        fuel_id = fuel, status = "BLOCKED_TECHNICAL", reason = conditionMessage(fit), input_rows = nrow(candidate)
      )
      next
    }
    comparison <- erse_key_compare(reference_keys[[fuel]], fit$estimator_keys)
    key_ledger[[length(key_ledger) + 1L]] <- data.table::data.table(
      stage = "estimator_vs_d065_primary", fuel_id = fuel, exact = comparison$exact,
      reference_rows = comparison$reference_n, observed_rows = comparison$observed_n,
      reference_only_rows = nrow(comparison$reference_only), observed_only_rows = nrow(comparison$observed_only),
      reference_key_hash = comparison$reference_hash, observed_key_hash = comparison$observed_hash
    )
    if (!comparison$exact) {
      failures[[length(failures) + 1L]] <- data.table::data.table(
        fuel_id = fuel, status = "BLOCKED_KEY_MISMATCH", reason = "Estimator keys differ from D-065 primary",
        input_rows = fit$input_n
      )
      next
    }
    if (fit$input_n != expected_rows[[fuel]] || fit$estimator_n != expected_rows[[fuel]]) {
      failures[[length(failures) + 1L]] <- data.table::data.table(
        fuel_id = fuel, status = "BLOCKED_SAMPLE", reason = "Unexpected primary row count", input_rows = fit$input_n
      )
      next
    }
    if (fit$agreement$within_rank != 36L || fit$agreement$terms != 36L ||
        fit$agreement$coefficient_max_abs_gap > 1e-8 || fit$agreement$residual_max_abs_gap > 1e-8) {
      failures[[length(failures) + 1L]] <- data.table::data.table(
        fuel_id = fuel, status = "BLOCKED_ESTIMATOR", reason = "Rank, term count, or within/fixest agreement failure",
        input_rows = fit$input_n
      )
      next
    }
    covariance <- fit$hac$hac4$assessment
    if (!covariance$positive_definite) {
      failures[[length(failures) + 1L]] <- data.table::data.table(
        fuel_id = fuel, status = "BLOCKED_HAC_COVARIANCE", reason = "HAC covariance is not positive definite",
        input_rows = fit$input_n
      )
      next
    }
    erse_save_model(fit, "primary", output_dir)
    contrasts <- erse_asymmetry_contrasts(fit, covariance, family_size = 12L)
    all_contrasts[[length(all_contrasts) + 1L]] <- contrasts
    results[[fuel]] <- fit
    model_ledger[[length(model_ledger) + 1L]] <- cbind(
      data.table::data.table(
        fuel_id = fuel, input_rows = fit$input_n, estimator_rows = fit$estimator_n,
        input_key_hash = erse_key_hash(fit$input_keys), estimator_key_hash = erse_key_hash(fit$estimator_keys),
        selection_status = fit$selection$status
      ),
      fit$agreement
    )
  }
  failure_table <- if (length(failures)) data.table::rbindlist(failures, fill = TRUE) else {
    data.table::data.table(fuel_id = character(), status = character(), reason = character(), input_rows = integer())
  }
  ledger <- if (length(model_ledger)) data.table::rbindlist(model_ledger, fill = TRUE) else data.table::data.table()
  contrasts <- if (length(all_contrasts)) data.table::rbindlist(all_contrasts, fill = TRUE) else data.table::data.table()
  key_checks <- data.table::rbindlist(key_ledger, fill = TRUE)
  main_table <- if (nrow(contrasts)) erse_asymmetry_main_table(contrasts) else data.table::data.table()
  data.table::fwrite(failure_table, file.path(output_dir, "failure_ledger.csv"))
  data.table::fwrite(ledger, file.path(output_dir, "model_ledger.csv"))
  data.table::fwrite(key_checks, file.path(output_dir, "key_comparison_ledger.csv"))
  data.table::fwrite(contrasts, file.path(output_dir, "all_linear_contrasts.csv"))
  data.table::fwrite(main_table, file.path(output_dir, "asymmetry_response_table.csv"))
  if (nrow(main_table) != 12L || nrow(contrasts) != 36L) {
    failure_table <- data.table::rbindlist(list(
      failure_table,
      data.table::data.table(
        fuel_id = NA_character_, status = "BLOCKED_CONTRAST_OUTPUT",
        reason = "Expected 12 table rows and 36 linear contrasts", input_rows = NA_integer_
      )
    ), fill = TRUE)
    data.table::fwrite(failure_table, file.path(output_dir, "failure_ledger.csv"))
  }
  package_versions <- vapply(erse_required_packages(), function(pkg) as.character(utils::packageVersion(pkg)), character(1))
  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
  metadata <- list(
    analysis_id = cfg$analysis_id,
    approval_decision = cfg$approval_decision,
    status = if (nrow(failure_table)) "COMPLETE_WITH_BLOCKED_CELLS" else "COMPLETE",
    input_sha256 = as.list(input_hashes),
    d065_reference_manifest_sha256 = cfg$reference_d065$execution_manifest_sha256,
    package_versions = as.list(package_versions),
    created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE)
  )
  erse_write_manifest(output_dir, metadata)
  message("ERSE asymmetry: complete; table at ", file.path(output_dir, "asymmetry_response_table.csv"))
  invisible(list(output_dir = output_dir, status = metadata$status, table = main_table))
}
