# D-065 registered ERSE weekly-adjustment execution. Run from repository root.

erse_sha256 <- function(path) digest::digest(file = path, algo = "sha256")

erse_required_packages <- function() {
  c("arrow", "data.table", "digest", "fixest", "ggplot2", "jsonlite")
}

erse_key_columns <- function() c("fuel_id", "research_site_id", "week")

erse_assert_unique <- function(x, keys = erse_key_columns(), label = "key table") {
  if (!all(keys %in% names(x))) stop(label, " is missing key columns")
  if (data.table::uniqueN(x, by = keys) != nrow(x)) stop(label, " has duplicate keys")
  invisible(TRUE)
}

erse_key_table <- function(x) {
  keys <- erse_key_columns()
  erse_assert_unique(x, keys, "estimation key table")
  out <- data.table::copy(x[, ..keys])
  data.table::setorderv(out, keys)
  out
}

erse_key_hash <- function(x) {
  x <- erse_key_table(x)
  digest::digest(paste(do.call(paste, c(x, sep = "\r")), collapse = "\n"), algo = "sha256")
}

erse_key_compare <- function(reference, observed) {
  keys <- erse_key_columns()
  reference <- erse_key_table(reference)
  observed <- erse_key_table(observed)
  list(
    exact = identical(reference, observed),
    reference_n = nrow(reference), observed_n = nrow(observed),
    reference_only = reference[!observed, on = keys],
    observed_only = observed[!reference, on = keys],
    reference_hash = erse_key_hash(reference), observed_hash = erse_key_hash(observed)
  )
}

erse_estimator_rows <- function(fit, n) {
  index <- seq_len(n)
  steps <- fit$obs_selection
  if (!length(steps)) return(list(status = "PARSED_NO_DROPS", kept = index, removed = integer()))
  for (step in steps) {
    if (!length(step)) next
    if (all(step < 0L)) {
      index <- index[step]
    } else if (all(step >= 1L) && all(step <= length(index))) {
      index <- index[step]
    } else {
      return(list(status = "UNPARSEABLE_SELECTION_STEPS", kept = integer(), removed = integer()))
    }
  }
  if (length(index) != stats::nobs(fit)) {
    return(list(status = "SELECTION_NOBS_MISMATCH", kept = integer(), removed = integer()))
  }
  list(status = "PARSED", kept = index, removed = setdiff(seq_len(n), index))
}

erse_time_terms <- function(fuel) {
  c(paste0("change_", fuel, "_lag", 1:4),
    "weekly_specific_change_cents", paste0("tax_change_lag", 1:3))
}

erse_design_matrix <- function(x, fuel) {
  bands <- c("n_0_1000m", "n_1000_2500m", "n_2500_5000m")
  terms <- erse_time_terms(fuel)
  if (!all(c(bands, terms) %in% names(x))) stop("Model data are missing registered regressors")
  values <- as.matrix(x[, ..terms])
  values[, 1:4] <- values[, 1:4, drop = FALSE] * 100
  out <- do.call(cbind, lapply(bands, function(band) x[[band]] * values))
  colnames(out) <- unlist(lapply(bands, function(band) paste0(band, "__", c(
    paste0("cost_lag", 1:4), "tax_lag0", paste0("tax_lag", 1:3)
  ))))
  storage.mode(out) <- "double"
  out
}

erse_formula <- function(term_names) {
  stats::as.formula(paste0("price_change_cents ~ ", paste(term_names, collapse = " + "),
                           " | research_site_id + week"))
}

erse_covariance_assessment <- function(covariance) {
  covariance <- (covariance + t(covariance)) / 2
  values <- eigen(covariance, symmetric = TRUE, only.values = TRUE)$values
  tolerance <- sqrt(.Machine$double.eps) * max(abs(values))
  rank <- qr(covariance)$rank
  list(
    raw = covariance, rank = rank, eigenvalues = values,
    min_eigenvalue = min(values), max_eigenvalue = max(values),
    numerical_tolerance = tolerance,
    positive_definite = rank == nrow(covariance) && min(values) > tolerance,
    condition = if (rank == nrow(covariance)) kappa(covariance, exact = TRUE) else Inf
  )
}

erse_hac_diagnostics <- function(hac, covariance, bandwidth) {
  observed <- hac$calendar_offsets
  data.table::data.table(
    bandwidth = bandwidth, observed_weeks = hac$observed_weeks,
    calendar_first_offset = min(observed), calendar_last_offset = max(observed),
    calendar_span_weeks = max(observed) - min(observed) + 1L,
    covariance_rank = covariance$rank, covariance_min_eigenvalue = covariance$min_eigenvalue,
    covariance_max_eigenvalue = covariance$max_eigenvalue,
    covariance_condition = covariance$condition,
    covariance_positive_definite = covariance$positive_definite,
    covariance_numerical_tolerance = covariance$numerical_tolerance
  )
}

erse_hac_pair_counts <- function(hac, bandwidth) {
  observed <- hac$calendar_offsets
  data.table::data.table(
    bandwidth = 0:bandwidth,
    score_pairs = vapply(0:bandwidth, function(lag) sum((observed - lag) %in% observed), integer(1))
  )
}

erse_fit_one <- function(x, fuel, bandwidths = 4L) {
  x <- data.table::copy(x)
  x[, week := as.Date(week)]
  required <- c(erse_key_columns(), "price_change_cents", c("n_0_1000m", "n_1000_2500m", "n_2500_5000m"), erse_time_terms(fuel))
  if (!all(required %in% names(x))) stop("Model data are incomplete")
  if (anyNA(x[, ..required])) stop("Registered model data have missing values")
  erse_assert_unique(x, label = "registered model input")
  design <- erse_design_matrix(x, fuel)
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
  if (inherits(fixest_fit, "error")) stop("Equivalent fixest fit failed: ", conditionMessage(fixest_fit))
  selection <- erse_estimator_rows(fixest_fit, nrow(x))
  if (!startsWith(selection$status, "PARSED")) stop("Could not recover equivalent fixest estimator rows")
  estimator_x <- x[selection$kept]
  x_raw <- as.matrix(estimator_x[, ..term_names])
  f <- list(estimator_x$research_site_id, estimator_x$week)
  x_within <- fixest::demean(x_raw, f = f)
  y_within <- as.numeric(fixest::demean(estimator_x$price_change_cents, f = f))
  rank <- qr(x_within)$rank
  if (rank != ncol(x_within)) stop("Within matrix rank failure: ", rank, "/", ncol(x_within))
  ols <- stats::lm.fit(x_within, y_within)
  if (any(!is.finite(ols$coefficients)) || any(!is.finite(ols$residuals))) stop("Within OLS returned non-finite values")
  fixest_coef <- stats::coef(fixest_fit)
  if (!identical(names(ols$coefficients), names(fixest_coef))) stop("Within/fixest coefficient term mismatch")
  fixest_residual <- as.numeric(stats::resid(fixest_fit))
  if (length(fixest_residual) != length(ols$residuals)) stop("Within/fixest residual length mismatch")
  coefficient_gap <- max(abs(ols$coefficients - fixest_coef))
  residual_gap <- max(abs(ols$residuals - fixest_residual))
  if (!is.finite(coefficient_gap) || !is.finite(residual_gap) || coefficient_gap > 1e-8 || residual_gap > 1e-8) {
    stop("Within/fixest agreement failed: coefficient gap=", format(coefficient_gap), "; residual gap=", format(residual_gap))
  }
  hac <- lapply(as.integer(bandwidths), function(bandwidth) {
    raw <- erse_calendar_hac(x_within, ols$residuals, estimator_x$week, bandwidth)
    assessment <- erse_covariance_assessment(raw$covariance)
    list(bandwidth = bandwidth, hac = raw, assessment = assessment,
         diagnostics = erse_hac_diagnostics(raw, assessment, bandwidth),
         pair_counts = erse_hac_pair_counts(raw, bandwidth))
  })
  names(hac) <- paste0("hac", bandwidths)
  list(
    status = "PASS", fuel = as.character(fuel), formula = paste(deparse(formula), collapse = " "),
    input_n = nrow(x), estimator_n = nrow(estimator_x), selection = selection,
    input_keys = erse_key_table(x), estimator_keys = erse_key_table(estimator_x),
    design = x_raw, within_x = x_within, within_y = y_within,
    coefficients = ols$coefficients, residuals = ols$residuals,
    fixest_fit = fixest_fit, warnings = warnings,
    dropped_terms = fixest_fit$collin.var,
    agreement = data.table::data.table(coefficient_max_abs_gap = coefficient_gap, residual_max_abs_gap = residual_gap,
                                       fixest_nobs = stats::nobs(fixest_fit), within_rank = rank,
                                       terms = ncol(x_within)),
    hac = hac
  )
}

erse_contrast_specs <- function(fuel, coefficient_names) {
  bands <- c("n_0_1000m", "n_1000_2500m", "n_2500_5000m")
  band_labels <- c("0–1 km", "1–2.5 km", "2.5–5 km")
  term <- function(band, i) paste0(band, "__cost_lag", i)
  rows <- list()
  add <- function(label, quantity, horizon, weights) {
    vector <- setNames(rep(0, length(coefficient_names)), coefficient_names)
    vector[names(weights)] <- weights
    rows[[length(rows) + 1L]] <<- list(label = label, quantity = quantity, horizon = horizon, vector = vector)
  }
  for (index in seq_along(bands)) {
    band <- bands[[index]]
    label <- band_labels[[index]]
    add(label, "C1", 1L, setNames(10, term(band, 1L)))
    add(label, "C2", 2L, setNames(rep(10, 2L), term(band, 1:2)))
    add(label, "C4", 4L, setNames(rep(10, 4L), term(band, 1:4)))
    add(label, "C4 minus C1", NA_integer_, setNames(rep(10, 3L), term(band, 2:4)))
    add(label, "C4 minus C2", NA_integer_, setNames(rep(10, 2L), term(band, 3:4)))
  }
  for (quantity in c("C1", "C2", "C4", "C4 minus C1", "C4 minus C2")) {
    near <- switch(quantity,
      "C1" = setNames(10, term(bands[[1L]], 1L)),
      "C2" = setNames(rep(10, 2L), term(bands[[1L]], 1:2)),
      "C4" = setNames(rep(10, 4L), term(bands[[1L]], 1:4)),
      "C4 minus C1" = setNames(rep(10, 3L), term(bands[[1L]], 2:4)),
      "C4 minus C2" = setNames(rep(10, 2L), term(bands[[1L]], 3:4))
    )
    far <- switch(quantity,
      "C1" = setNames(10, term(bands[[3L]], 1L)),
      "C2" = setNames(rep(10, 2L), term(bands[[3L]], 1:2)),
      "C4" = setNames(rep(10, 4L), term(bands[[3L]], 1:4)),
      "C4 minus C1" = setNames(rep(10, 3L), term(bands[[3L]], 2:4)),
      "C4 minus C2" = setNames(rep(10, 2L), term(bands[[3L]], 3:4))
    )
    weights <- c(near, stats::setNames(-far, names(far)))
    add("0–1 km minus 2.5–5 km", quantity, if (quantity %chin% c("C1", "C2", "C4")) as.integer(sub("C", "", quantity)) else NA_integer_, weights)
  }
  rows
}

erse_contrasts <- function(result, covariance, family_size = 40L) {
  specifications <- erse_contrast_specs(result$fuel, names(result$coefficients))
  critical_pointwise <- stats::qnorm(.975)
  critical_simultaneous <- stats::qnorm(1 - .05 / (2 * family_size))
  covariance_ok <- covariance$positive_definite
  out <- lapply(specifications, function(specification) {
    estimate <- sum(specification$vector * result$coefficients)
    variance <- drop(t(specification$vector) %*% covariance$raw %*% specification$vector)
    status <- if (!covariance_ok) "WITHHELD_HAC_COVARIANCE" else if (!is.finite(variance) || variance <= 0) "WITHHELD_CONTRAST_VARIANCE" else "CERTIFIED"
    std_error <- if (status == "CERTIFIED") sqrt(variance) else NA_real_
    data.table::data.table(
      fuel_id = result$fuel, band_or_comparison = specification$label,
      quantity = specification$quantity, horizon_weeks = specification$horizon,
      estimate_cents_per_litre_per_neighbour = estimate, contrast_variance = variance,
      std_error = std_error, family_size = family_size,
      pointwise_critical = critical_pointwise, simultaneous_critical = critical_simultaneous,
      inference_status = status,
      ci_pointwise_low = if (status == "CERTIFIED") estimate - critical_pointwise * std_error else NA_real_,
      ci_pointwise_high = if (status == "CERTIFIED") estimate + critical_pointwise * std_error else NA_real_,
      ci_simultaneous_low = if (status == "CERTIFIED") estimate - critical_simultaneous * std_error else NA_real_,
      ci_simultaneous_high = if (status == "CERTIFIED") estimate + critical_simultaneous * std_error else NA_real_
    )
  })
  data.table::rbindlist(out)
}

erse_matrix_table <- function(x) {
  out <- data.table::as.data.table(as.table(x))
  data.table::setnames(out, c("term_row", "term_column", "covariance"))
  out
}

erse_save_model <- function(result, variant, output_dir) {
  file_stub <- paste0(variant, "_fuel", result$fuel)
  data.table::fwrite(data.table::data.table(term = names(result$coefficients), estimate = as.numeric(result$coefficients)),
                     file.path(output_dir, paste0("coefficients_", file_stub, ".csv")))
  data.table::fwrite(result$agreement, file.path(output_dir, paste0("fixest_agreement_", file_stub, ".csv")))
  data.table::fwrite(data.table::data.table(warning = result$warnings), file.path(output_dir, paste0("warnings_", file_stub, ".csv")))
  dropped <- if (length(result$dropped_terms)) data.table::data.table(dropped_term = result$dropped_terms) else data.table::data.table(dropped_term = character())
  data.table::fwrite(dropped, file.path(output_dir, paste0("dropped_terms_", file_stub, ".csv")))
  arrow::write_parquet(result$input_keys, file.path(output_dir, paste0("input_keys_", file_stub, ".parquet")))
  arrow::write_parquet(result$estimator_keys, file.path(output_dir, paste0("estimator_keys_", file_stub, ".parquet")))
  lapply(result$hac, function(entry) {
    suffix <- paste0(file_stub, "_hac", entry$bandwidth)
    saveRDS(entry$assessment$raw, file.path(output_dir, paste0("covariance_", suffix, ".rds")))
    data.table::fwrite(erse_matrix_table(entry$assessment$raw), file.path(output_dir, paste0("covariance_", suffix, ".csv")))
    data.table::fwrite(entry$diagnostics, file.path(output_dir, paste0("hac_diagnostics_", suffix, ".csv")))
    data.table::fwrite(entry$pair_counts, file.path(output_dir, paste0("hac_score_pairs_", suffix, ".csv")))
  })
  invisible(TRUE)
}

erse_smoke_panel <- function(panel, sites_per_fuel = 100L) {
  selected <- panel[, {
    complete <- .SD[, .N, by = research_site_id][N == data.table::uniqueN(week)]
    list(research_site_id = head(sort(complete$research_site_id), sites_per_fuel))
  }, by = fuel_id]
  out <- merge(panel, selected, by = c("fuel_id", "research_site_id"), all = FALSE, sort = FALSE)
  if (out[, data.table::uniqueN(week), by = fuel_id][, data.table::uniqueN(V1)] != 1L) stop("Smoke selection does not share a common calendar")
  out
}

erse_write_manifest <- function(output_dir, metadata) {
  paths <- list.files(output_dir, recursive = TRUE, full.names = TRUE)
  paths <- paths[basename(paths) != "manifest.json"]
  hashes <- vapply(paths, erse_sha256, character(1))
  names(hashes) <- gsub("\\\\", "/", substring(paths, nchar(output_dir) + 2L))
  metadata$output_sha256 <- as.list(hashes)
  jsonlite::write_json(metadata, file.path(output_dir, "manifest.json"), auto_unbox = TRUE, pretty = TRUE)
}

erse_response_plot <- function(contrasts) {
  bands <- c("0–1 km", "1–2.5 km", "2.5–5 km")
  x <- contrasts[quantity %chin% c("C1", "C2", "C4") & inference_status == "CERTIFIED" & band_or_comparison %chin% bands]
  x[, band_or_comparison := factor(band_or_comparison, levels = c("0–1 km", "1–2.5 km", "2.5–5 km"))]
  x[, horizon_label := factor(horizon_weeks, levels = c(1L, 2L, 4L), labels = c("1 week", "2 weeks", "4 weeks"))]
  x[, fuel_label := factor(fuel_id, levels = c("2101", "3201"), labels = c("Simple diesel", "Simple gasoline 95"))]
  ggplot2::ggplot(x, ggplot2::aes(x = horizon_label, y = estimate_cents_per_litre_per_neighbour, colour = band_or_comparison, group = band_or_comparison)) +
    ggplot2::geom_hline(yintercept = 0, linewidth = .35) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = ci_simultaneous_low, ymax = ci_simultaneous_high), width = .12, linewidth = .35) +
    ggplot2::geom_line(linewidth = .55) + ggplot2::geom_point(size = 1.6) +
    ggplot2::facet_wrap(~fuel_label) +
    ggplot2::labs(x = "Quotation-response horizon", y = "Cumulative differential price change (cents/litre per neighbour)",
                  colour = "Euclidean band", caption = "Primary model; Bartlett calendar HAC (4 weeks); Bonferroni-40 simultaneous 95% intervals.") +
    ggplot2::theme_minimal(base_size = 10) + ggplot2::theme(legend.position = "bottom")
}

run_erse_adjustment_execution_v1 <- function(overwrite = FALSE, smoke_sites_per_fuel = 100L) {
  required <- erse_required_packages()
  absent <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent)) stop("Missing required packages: ", paste(absent, collapse = ", "))
  library(data.table)
  root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  config_path <- file.path(root, "analysis/erse_adjustment_execution_v1.json")
  code_path <- file.path(root, "R/22_erse_adjustment_execution.R")
  test_path <- file.path(root, "tests/test_erse_adjustment_execution.R")
  hac_path <- file.path(root, "R/erse_calendar_hac.R")
  cfg <- jsonlite::read_json(config_path, simplifyVector = FALSE)
  if (!identical(cfg$analysis_id, "erse_adjustment_execution_v1") || !identical(cfg$approval_decision, "D-065") || !grepl("^REGISTERED", cfg$status)) stop("D-065 registered configuration is not active")
  source(hac_path)
  input_paths <- names(cfg$input_sha256)
  input_files <- setNames(file.path(root, input_paths), input_paths)
  if (!all(file.exists(input_files))) stop("A registered frozen input is absent")
  input_hashes <- vapply(input_files, erse_sha256, character(1)); names(input_hashes) <- input_paths
  if (!identical(unname(input_hashes), unname(unlist(cfg$input_sha256)))) stop("Frozen input hash differs from registered configuration")
  upstream_manifest <- jsonlite::read_json(file.path(root, "outputs/erse_fiscal_preflight_v1/manifest.json"), simplifyVector = FALSE)
  expected_panel_hash <- upstream_manifest$output_sha256$candidate_panel_with_tax_controls.parquet
  if (!identical(input_hashes[["outputs/erse_fiscal_preflight_v1/candidate_panel_with_tax_controls.parquet"]], expected_panel_hash)) stop("Frozen panel hash differs from upstream manifest")
  output_dir <- file.path(root, "outputs/erse_adjustment_execution_v1", "execution_v1")
  if (dir.exists(output_dir) && !overwrite) stop("Versioned output directory already exists: ", output_dir)
  if (dir.exists(output_dir) && overwrite) unlink(output_dir, recursive = TRUE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  file.copy(config_path, file.path(output_dir, basename(config_path)))
  file.copy(code_path, file.path(output_dir, basename(code_path)))
  file.copy(test_path, file.path(output_dir, basename(test_path)))
  file.copy(hac_path, file.path(output_dir, basename(hac_path)))
  message("ERSE: verified frozen hashes; loading panel once.")
  panel <- data.table::as.data.table(arrow::read_parquet(input_files[["outputs/erse_fiscal_preflight_v1/candidate_panel_with_tax_controls.parquet"]]))
  panel[, `:=`(fuel_id = as.character(fuel_id), research_site_id = as.character(research_site_id), week = as.Date(week))]
  erse_assert_unique(panel, label = "frozen ERSE panel")
  weeks <- panel[, .(weeks = data.table::uniqueN(week), rows = .N), by = fuel_id]
  if (!identical(sort(weeks$fuel_id), c("2101", "3201")) || any(weeks$weeks != 121L) || panel[ fuel_id == "2101", .N] != 288041L || panel[fuel_id == "3201", .N] != 297975L) stop("Frozen panel does not match registered row/week contract")
  common_weeks <- as.Date(Reduce(intersect, lapply(split(panel$week, panel$fuel_id), unique)), origin = "1970-01-01")
  if (length(common_weeks) != 121L) stop("Frozen panel lacks 121 shared response weeks")
  if (any(as.POSIXlt(common_weeks)$wday != 1L)) stop("Frozen panel response weeks are not Mondays")
  required_columns <- c("price_change_cents", "n_0_1000m", "n_1000_2500m", "n_2500_5000m", unlist(lapply(c("2101", "3201"), erse_time_terms)))
  if (anyNA(panel[, ..required_columns])) stop("Frozen panel has missing registered outcome/regressor values")
  data.table::fwrite(weeks, file.path(output_dir, "input_week_row_ledger.csv"))
  data.table::fwrite(data.table::data.table(week = sort(common_weeks)), file.path(output_dir, "common_response_weeks.csv"))
  data.table::fwrite(data.table::data.table(
    check = c("outcome_unit", "quotation_unit", "tax_unit", "primary_common_weeks"),
    value = c("price_change_cents: cents/litre", "100 * change_<fuel>_lag1:lag4: cents/litre",
              "weekly_specific_change_cents and lags: cents/litre", as.character(length(common_weeks))),
    status = "PASS"
  ), file.path(output_dir, "unit_and_calendar_checks.csv"))
  message("ERSE: running deterministic real-data smoke.")
  smoke <- erse_smoke_panel(panel, smoke_sites_per_fuel)
  smoke_results <- lapply(c("2101", "3201"), function(fuel) erse_fit_one(smoke[fuel_id == fuel], fuel, 4L))
  smoke_checks <- data.table::rbindlist(lapply(smoke_results, function(result) cbind(data.table::data.table(fuel_id = result$fuel, status = result$status, rows = result$estimator_n), result$agreement)))
  data.table::fwrite(smoke_checks, file.path(output_dir, "smoke_checks.csv"))
  if (any(smoke_checks$within_rank != 24L) || any(smoke_checks$coefficient_max_abs_gap > 1e-8) || any(smoke_checks$residual_max_abs_gap > 1e-8)) stop("Deterministic real-data smoke gate failed")
  message("ERSE: smoke passed; executing four registered fits.")
  variants <- list(primary = list(filter = function(x) x, bandwidths = c(4L, 2L, 8L), expected_weeks = 121L, expected_rows = c("2101" = 288041L, "3201" = 297975L)),
                   pre_2026 = list(filter = function(x) x[format(week, "%Y") != "2026"], bandwidths = 4L, expected_weeks = 107L, expected_rows = c("2101" = 257041L, "3201" = 265222L)))
  failures <- list(); model_results <- list(); all_contrasts <- list(); model_ledger <- list()
  for (variant in names(variants)) {
    spec <- variants[[variant]]
    for (fuel in c("2101", "3201")) {
      candidate <- spec$filter(panel[fuel_id == fuel])
      expected_n <- spec$expected_rows[[fuel]]
      if (data.table::uniqueN(candidate$week) != spec$expected_weeks) {
        failures[[length(failures) + 1L]] <- data.table::data.table(variant, fuel_id = fuel, status = "BLOCKED_SAMPLE", reason = "Unexpected response-week count", input_rows = nrow(candidate))
        next
      }
      try_result <- tryCatch(erse_fit_one(candidate, fuel, spec$bandwidths), error = function(e) e)
      if (inherits(try_result, "error")) {
        failures[[length(failures) + 1L]] <- data.table::data.table(variant, fuel_id = fuel, status = "BLOCKED_TECHNICAL", reason = conditionMessage(try_result), input_rows = nrow(candidate))
        next
      }
      result <- try_result
      if (result$input_n != expected_n) {
        failures[[length(failures) + 1L]] <- data.table::data.table(variant, fuel_id = fuel, status = "BLOCKED_SAMPLE", reason = "Unexpected input row count", input_rows = result$input_n)
        next
      }
      erse_save_model(result, variant, output_dir)
      model_results[[paste(variant, fuel, sep = "_")]] <- result
      model_ledger[[length(model_ledger) + 1L]] <- cbind(data.table::data.table(variant, fuel_id = fuel, input_rows = result$input_n, estimator_rows = result$estimator_n,
        estimator_key_hash = erse_key_hash(result$estimator_keys), input_key_hash = erse_key_hash(result$input_keys), selection_status = result$selection$status), result$agreement)
      for (entry in result$hac) {
        contrasts <- erse_contrasts(result, entry$assessment)
        contrasts[, `:=`(variant = variant, hac_bandwidth = entry$bandwidth)]
        all_contrasts[[length(all_contrasts) + 1L]] <- contrasts
        data.table::fwrite(contrasts, file.path(output_dir, paste0("contrasts_", variant, "_fuel", fuel, "_hac", entry$bandwidth, ".csv")))
      }
    }
  }
  failure_table <- if (length(failures)) data.table::rbindlist(failures, fill = TRUE) else data.table::data.table(variant = character(), fuel_id = character(), status = character(), reason = character(), input_rows = integer())
  ledger <- if (length(model_ledger)) data.table::rbindlist(model_ledger, fill = TRUE) else data.table::data.table()
  contrast_table <- if (length(all_contrasts)) data.table::rbindlist(all_contrasts, fill = TRUE) else data.table::data.table()
  data.table::fwrite(failure_table, file.path(output_dir, "failure_ledger.csv"))
  data.table::fwrite(ledger, file.path(output_dir, "model_ledger.csv"))
  data.table::fwrite(contrast_table, file.path(output_dir, "all_contrasts.csv"))
  primary <- contrast_table[variant == "primary" & hac_bandwidth == 4L]
  primary_valid <- nrow(primary) == 40L
  plot_status <- data.table::data.table(status = "NOT_CREATED", reason = "No primary simultaneous interval excludes zero")
  if (primary_valid && any(primary$inference_status == "CERTIFIED" & (primary$ci_simultaneous_low > 0 | primary$ci_simultaneous_high < 0))) {
    plot <- erse_response_plot(primary)
    saveRDS(plot, file.path(output_dir, "primary_response_horizons_plot.rds"))
    ggplot2::ggsave(file.path(output_dir, "primary_response_horizons_plot.png"), plot, width = 180, height = 120, units = "mm", dpi = 300, limitsize = FALSE)
    ggplot2::ggsave(file.path(output_dir, "primary_response_horizons_plot.pdf"), plot, width = 180, height = 120, units = "mm", limitsize = FALSE)
    plot_status <- data.table::data.table(status = "CREATED", reason = "At least one primary Bonferroni-40 simultaneous interval excludes zero")
  }
  data.table::fwrite(plot_status, file.path(output_dir, "conditional_plot_status.csv"))
  package_versions <- vapply(erse_required_packages(), function(pkg) as.character(utils::packageVersion(pkg)), character(1))
  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
  metadata <- list(analysis_id = cfg$analysis_id, approval_decision = cfg$approval_decision, status = if (nrow(failure_table)) "COMPLETE_WITH_BLOCKED_CELLS" else "COMPLETE",
                   input_sha256 = as.list(input_hashes), package_versions = as.list(package_versions),
                   smoke_sites_per_fuel = smoke_sites_per_fuel, created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE))
  erse_write_manifest(output_dir, metadata)
  message("ERSE: complete; outputs at ", output_dir)
  invisible(list(output_dir = output_dir, status = metadata$status, primary_contrasts = primary, plot_status = plot_status))
}
