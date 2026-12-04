run_traffic_sensitivity_141 <- function(
    h2_dir = file.path("outputs", "network_pricing_checks_134_followup_v3"),
    traffic_dir = file.path("data", "derived", "traffic_preflight_141"),
    output_dir = file.path("outputs", "traffic_sensitivity_141")) {
  stopifnot(requireNamespace("data.table", quietly = TRUE))
  stopifnot(requireNamespace("fixest", quietly = TRUE))
  stopifnot(requireNamespace("digest", quietly = TRUE))
  stopifnot(requireNamespace("jsonlite", quietly = TRUE))
  library(data.table)
  library(fixest)

  if (dir.exists(output_dir)) stop("Refusing to overwrite existing output_dir: ", output_dir)
  dir.create(output_dir, recursive = TRUE)
  hash_file <- function(path) digest::digest(file = path, algo = "sha256")
  hash_keys <- function(d) digest::digest(paste(d[order(research_site_id, fuel_id), paste(research_site_id, fuel_id, sep = "|")], collapse = "\n"), algo = "sha256")
  input_paths <- c(
    traffic = file.path(traffic_dir, "h2_traffic_covariates.csv"),
    sample = file.path(h2_dir, "local_level_analysis_sample_road.csv"),
    formulas = file.path(h2_dir, "local_level_model_formulas.csv"),
    coefficients = file.path(h2_dir, "local_level_model_coefficients.csv"),
    manifest = file.path(traffic_dir, "manifest.json")
  )
  if (!all(file.exists(input_paths))) stop("Missing required inputs: ", paste(names(input_paths)[!file.exists(input_paths)], collapse = ", "))

  manifest <- jsonlite::fromJSON(input_paths[["manifest"]], simplifyDataFrame = TRUE)
  manifest_entries <- rbindlist(list(as.data.table(manifest$inputs), as.data.table(manifest$outputs), as.data.table(manifest$code)), fill = TRUE)
  manifest_entries[, exists_now := file.exists(path)]
  manifest_entries[, sha256_now := vapply(path, function(p) if (file.exists(p)) hash_file(p) else NA_character_, character(1))]
  manifest_entries[, hash_match := exists_now & sha256 == sha256_now]
  if (any(!manifest_entries$hash_match)) stop("Stage-141 manifest hash check failed")

  traffic <- fread(input_paths[["traffic"]])
  sample <- fread(input_paths[["sample"]])
  formulas <- fread(input_paths[["formulas"]])
  saved_coefficients <- fread(input_paths[["coefficients"]])
  key_cols <- c("research_site_id", "fuel_id")
  if (sample[, anyDuplicated(.SD), .SDcols = key_cols]) stop("Saved H2 road sample has duplicate keys")
  if (traffic[, anyDuplicated(.SD), .SDcols = key_cols]) stop("Traffic table has duplicate keys")
  if (!identical(sort(sample$fuel_id), sort(traffic$fuel_id))) stop("Fuel support mismatch before join")
  left_anti <- sample[!traffic, on = key_cols]
  right_anti <- traffic[!sample, on = key_cols]
  if (nrow(left_anti) || nrow(right_anti)) stop("H2/traffic anti-join is non-empty")
  joined <- merge(sample, traffic[, c(key_cols, "nilu_area_lv_adt_100m", "nilu_area_lv_adt_250m"), with = FALSE], by = key_cols, all = FALSE, sort = FALSE)
  expected_n <- c(`2101` = 1393L, `3201` = 1390L)
  observed_n <- joined[, .N, by = fuel_id]
  if (!identical(setNames(observed_n$N, as.character(observed_n$fuel_id)), expected_n)) stop("Joined H2 row counts do not match 1393 / 1390")

  ssc_h2 <- ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
  settings_text <- "fixest::feols; vcov=~municipality; fixef.rm=none; SSC(K.adj=TRUE,K.fixef=nonnested,G.adj=TRUE,G.df=min,t.df=min)"
  target_term <- "hypermarket_0_1_present"
  results <- list()
  add_row <- function(fit, fuel, comparison, variant, traffic_term, keys, formula_text, baseline_estimate) {
    if (!(target_term %in% names(coef(fit)))) stop("Target term absorbed: ", fuel, " / ", comparison, " / ", variant)
    ct <- coeftable(fit)
    ci <- confint(fit, parm = target_term, level = .95)[target_term, ]
    traffic_sd <- if (is.na(traffic_term)) NA_real_ else {
      zfit <- feols(as.formula(sprintf("%s ~ 1 | brand^district", traffic_term)), data = keys, fixef.rm = "none", warn = FALSE, notes = FALSE)
      sd(resid(zfit))
    }
    data.table(
      fuel_id = fuel,
      comparison,
      variant,
      traffic_term,
      estimate_cents_per_litre = as.numeric(ct[target_term, "Estimate"]),
      change_from_same_key_base_cents = as.numeric(ct[target_term, "Estimate"]) - baseline_estimate,
      ci95_pointwise_low = as.numeric(ci[1]),
      ci95_pointwise_high = as.numeric(ci[2]),
      p_value = as.numeric(ct[target_term, "Pr(>|t|)"]),
      n = nobs(fit),
      municipalities = uniqueN(keys$municipality),
      key_sha256 = hash_keys(keys),
      added_traffic_within_fe_sd = traffic_sd,
      formula = formula_text,
      settings = settings_text,
      dropped_terms = paste(fit$collin.var %||% character(), collapse = ";"),
      status = "estimated",
      block_reason = NA_character_
    )
  }
  `%||%` <- function(x, y) if (is.null(x)) y else x
  for (fuel in c(2101L, 3201L)) {
    frow <- formulas[fuel_id == fuel & metric == "road" & model_id == "brand_district_controls"]
    if (nrow(frow) != 1L) stop("Expected one saved road controls formula for fuel ", fuel)
    base_formula <- frow$formula[[1]]
    saved <- saved_coefficients[fuel_id == fuel & metric == "road" & model_id == "brand_district_controls" & term == target_term]
    if (nrow(saved) != 1L) stop("Expected one saved target coefficient for fuel ", fuel)
    d_full <- joined[fuel_id == fuel]
    full_base <- feols(as.formula(base_formula), data = d_full, vcov = ~municipality, ssc = ssc_h2, fixef.rm = "none", warn = FALSE, notes = FALSE)
    if (abs(coef(full_base)[[target_term]] - saved$estimate[[1]]) > 1e-8) stop("Saved H2 baseline did not reproduce for fuel ", fuel)
    results[[length(results) + 1L]] <- add_row(full_base, fuel, "saved_full_key_replication", "base", NA_character_, d_full, base_formula, coef(full_base)[[target_term]])

    d_250 <- d_full[!is.na(nilu_area_lv_adt_250m)]
    if (nrow(d_250) != expected_n[[as.character(fuel)]]) stop("250m traffic lost a frozen H2 key for fuel ", fuel)
    fit_250_base <- feols(as.formula(base_formula), data = d_250, vcov = ~municipality, ssc = ssc_h2, fixef.rm = "none", warn = FALSE, notes = FALSE)
    formula_250 <- sub("\\|", "+ log1p(nilu_area_lv_adt_250m) |", base_formula)
    fit_250 <- feols(as.formula(formula_250), data = d_250, vcov = ~municipality, ssc = ssc_h2, fixef.rm = "none", warn = FALSE, notes = FALSE)
    results[[length(results) + 1L]] <- add_row(fit_250_base, fuel, "full_250m_support", "base", NA_character_, d_250, base_formula, coef(fit_250_base)[[target_term]])
    results[[length(results) + 1L]] <- add_row(fit_250, fuel, "full_250m_support", "plus_250m", "log1p(nilu_area_lv_adt_250m)", d_250, formula_250, coef(fit_250_base)[[target_term]])

    d_both <- d_full[!is.na(nilu_area_lv_adt_250m) & !is.na(nilu_area_lv_adt_100m)]
    expected_both <- if (fuel == 2101L) 1384L else 1382L
    if (nrow(d_both) != expected_both) stop("100m/250m common support count mismatch for fuel ", fuel)
    fit_both_base <- feols(as.formula(base_formula), data = d_both, vcov = ~municipality, ssc = ssc_h2, fixef.rm = "none", warn = FALSE, notes = FALSE)
    formula_100 <- sub("\\|", "+ log1p(nilu_area_lv_adt_100m) |", base_formula)
    fit_both_250 <- feols(as.formula(formula_250), data = d_both, vcov = ~municipality, ssc = ssc_h2, fixef.rm = "none", warn = FALSE, notes = FALSE)
    fit_both_100 <- feols(as.formula(formula_100), data = d_both, vcov = ~municipality, ssc = ssc_h2, fixef.rm = "none", warn = FALSE, notes = FALSE)
    results[[length(results) + 1L]] <- add_row(fit_both_base, fuel, "common_100m_250m_support", "base", NA_character_, d_both, base_formula, coef(fit_both_base)[[target_term]])
    results[[length(results) + 1L]] <- add_row(fit_both_250, fuel, "common_100m_250m_support", "plus_250m", "log1p(nilu_area_lv_adt_250m)", d_both, formula_250, coef(fit_both_base)[[target_term]])
    results[[length(results) + 1L]] <- add_row(fit_both_100, fuel, "common_100m_250m_support", "plus_100m", "log1p(nilu_area_lv_adt_100m)", d_both, formula_100, coef(fit_both_base)[[target_term]])
  }
  result_table <- rbindlist(results, fill = TRUE)
  fwrite(result_table, file.path(output_dir, "traffic_sensitivity_results.csv"))
  writeLines(c(
    "Exploratory H2 ambient traffic sensitivity only.",
    "NILU label: G-SWIFT modelled average daily light-vehicle traffic, release 2026, reference year unspecified.",
    "Join: research_site_id + fuel_id, one-to-one; left anti-join=0; right anti-join=0.",
    "CAOP municipality labels and INE covariates were not used; baseline stage-134 municipality labels remain clustering labels.",
    paste("Stage-141 manifest hash verification:", nrow(manifest_entries), "entries matched."),
    paste("Input hashes:", paste(names(input_paths), vapply(input_paths, hash_file, character(1)), sep = "=", collapse = "; ")),
    paste("Runner SHA-256:", hash_file("R/traffic_sensitivity_141.R")),
    paste("Result table SHA-256:", hash_file(file.path(output_dir, "traffic_sensitivity_results.csv")))
  ), file.path(output_dir, "provenance.txt"))
  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
  invisible(output_dir)
}
