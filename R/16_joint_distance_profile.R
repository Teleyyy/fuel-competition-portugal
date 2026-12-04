# Registered joint distance-profile execution (D-060). Run from repository root.
jdp_sha256 <- function(path) digest::digest(file = path, algo = "sha256")
jdp_key_columns <- function() c("research_site_id", "fuel_id", "year", "threshold_name")
jdp_assert_unique <- function(x, keys, label) {
  if (!all(keys %in% names(x))) stop(label, " is missing key columns")
  if (anyDuplicated(x, by = keys)) stop(label, " has duplicate keys")
  invisible(TRUE)
}
jdp_assert_complete <- function(x, columns, label) {
  missing_columns <- setdiff(columns, names(x))
  if (length(missing_columns)) stop(label, " is missing required columns: ", paste(missing_columns, collapse = ", "))
  if (anyNA(x[, ..columns])) stop(label, " has missing values in required columns")
  invisible(TRUE)
}
jdp_same_values <- function(x, y) identical(is.na(x), is.na(y)) && all(is.na(x) | is.na(y) | as.character(x) == as.character(y))
jdp_fixed_effect_sample <- function(data) {
  sizes <- data[, .N, by = .(municipality, year)]
  joined <- merge(data, sizes, by = c("municipality", "year"), all.x = TRUE, sort = FALSE)
  list(data = joined[N >= 2L][, N := NULL], removed_cells = sum(sizes$N == 1L), removed_observations = sum(sizes[N == 1L, N]))
}
jdp_sample_key_hash <- function(data) digest::digest(paste(do.call(paste, c(data[order(research_site_id, year), .(research_site_id, year, fuel_id, threshold_name)], sep = "\r")), collapse = "\n"), algo = "sha256")
jdp_bonferroni_critical <- function(clusters, family_size = 132L) {
  if (!is.finite(clusters) || clusters < 2L) stop("At least two clusters are required")
  stats::qt(1 - 0.05 / (2 * family_size), df = clusters - 1L)
}
jdp_make_blocks <- function(easting, northing, size_m, shift_e = 0, shift_n = 0) {
  if (any(!is.finite(easting)) || any(!is.finite(northing))) stop("Spatial-grid coordinates are incomplete")
  paste(floor((easting - shift_e) / size_m), floor((northing - shift_n) / size_m), sep = "_")
}
jdp_assert_exposure_terms <- function(coefficient_names, exposure_terms, transformed = FALSE) {
  absent <- setdiff(exposure_terms, coefficient_names)
  if (length(absent)) stop(if (transformed) "A transformed exposure was dropped: " else "A raw exposure was dropped: ", paste(absent, collapse = ", "))
  invisible(TRUE)
}
jdp_tail_table <- function(exposure_results, tolerances = c(0.05, 0.1, 0.2)) {
  required <- c("lower_m", "upper_m", "ci_simultaneous_low", "ci_simultaneous_high")
  if (!all(required %in% names(exposure_results))) stop("Tail input lacks simultaneous intervals")
  x <- data.table::as.data.table(exposure_results)[order(upper_m)]
  if (anyDuplicated(x, by = c("lower_m", "upper_m"))) stop("Tail input has duplicate bands")
  rows <- list()
  for (endpoint in x$upper_m) for (tol in tolerances) {
    tail <- x[lower_m >= endpoint]
    rows[[length(rows) + 1L]] <- if (!nrow(tail)) data.table::data.table(endpoint_m = endpoint, tolerance_cents = tol, remaining_bands = 0L, all_remaining_intervals_inside_tolerance = NA, tail_envelope_cents = NA_real_, tail_status = "not_assessable_empty_tail") else data.table::data.table(endpoint_m = endpoint, tolerance_cents = tol, remaining_bands = nrow(tail), all_remaining_intervals_inside_tolerance = all(tail$ci_simultaneous_low >= -tol & tail$ci_simultaneous_high <= tol), tail_envelope_cents = sum(pmax(abs(tail$ci_simultaneous_low), abs(tail$ci_simultaneous_high))), tail_status = "assessed")
  }
  data.table::rbindlist(rows)
}
jdp_covariance_result <- function(fit, cluster, ssc_settings) {
  raw <- suppressWarnings(fixest::vcov_cluster(fit, cluster = cluster, ssc = ssc_settings, vcov_fix = FALSE))
  values <- eigen((raw + t(raw)) / 2, symmetric = TRUE, only.values = TRUE)$values
  tolerance <- sqrt(.Machine$double.eps) * max(1, max(abs(values)))
  list(raw = raw, used = suppressWarnings(fixest::vcov_cluster(fit, cluster = cluster, ssc = ssc_settings, vcov_fix = TRUE)), min_eigenvalue_raw = min(values), max_eigenvalue_raw = max(values), repair_required = min(values) < -tolerance, numerical_tolerance = tolerance)
}
jdp_matrix_table <- function(mat) {
  x <- data.table::as.data.table(as.table(mat))
  data.table::setnames(x, c("term_row", "term_column", "covariance"))
  x
}
jdp_coefficient_table <- function(fit, covariance, clusters, family_id, metadata) {
  estimate <- stats::coef(fit); standard_error <- sqrt(diag(covariance)); df <- clusters - 1L
  pointwise_critical <- stats::qt(0.975, df = df); simultaneous_critical <- jdp_bonferroni_critical(clusters)
  x <- data.table::data.table(term = names(estimate), estimate = as.numeric(estimate), std_error = as.numeric(standard_error), statistic = as.numeric(estimate / standard_error), p_value = 2 * stats::pt(abs(estimate / standard_error), df = df, lower.tail = FALSE), clusters = clusters, degrees_freedom = df, family_id = family_id, family_size = 132L, pointwise_critical, simultaneous_critical, ci_pointwise_low = as.numeric(estimate - pointwise_critical * standard_error), ci_pointwise_high = as.numeric(estimate + pointwise_critical * standard_error), ci_simultaneous_low = as.numeric(estimate - simultaneous_critical * standard_error), ci_simultaneous_high = as.numeric(estimate + simultaneous_critical * standard_error))
  cbind(metadata[rep(1L, nrow(x))], x)
}
jdp_profile_plot <- function(coefficients, fuel_id, fuel_label) {
  selected_fuel <- as.character(fuel_id)
  coefficients[, fuel_id := as.character(coefficients[["fuel_id"]])]
  x <- data.table::copy(coefficients[analysis_variant == "primary_raw" & fuel_id == selected_fuel & term_type == "exposure"])
  if (nrow(x) != 66L) stop("Profile plot requires 33 bands for each metric")
  x[, metric_label := factor(metric, levels = c("euclidean", "directed_road"), labels = c("Euclidean", "Directed road"))]
  detail <- copy(x[upper_m <= 5000]); x[, view := "Full 0–40 km"]; detail[, view := "0–5 km detail"]
  x <- data.table::rbindlist(list(x, detail)); x[, view := factor(view, levels = c("Full 0–40 km", "0–5 km detail"))]
  ggplot2::ggplot(x, ggplot2::aes(x = (lower_m + upper_m) / 2000, y = estimate)) + ggplot2::geom_hline(yintercept = 0, colour = viz_colors[["steel"]], linewidth = 0.45) + ggplot2::geom_errorbar(ggplot2::aes(ymin = ci_simultaneous_low, ymax = ci_simultaneous_high), colour = viz_colors[["navy"]], width = 0, linewidth = 0.55) + ggplot2::geom_errorbar(ggplot2::aes(ymin = ci_pointwise_low, ymax = ci_pointwise_high), colour = viz_colors[["sky"]], width = 0, linewidth = 0.8) + ggplot2::geom_segment(ggplot2::aes(x = lower_m / 1000, xend = upper_m / 1000, y = estimate, yend = estimate), colour = viz_colors[["orange"]], linewidth = 0.8) + ggplot2::geom_point(colour = viz_colors[["orange"]], size = 1.7) + ggplot2::facet_grid(metric_label ~ view, scales = "free_x") + ggplot2::labs(title = paste0("Joint distance profile: ", fuel_label), subtitle = "All 33 bands enter jointly; the two metrics use different competitor sets.", x = "Distance band (km; horizontal segment shows actual band width)", y = "Conditional association (cents/litre per additional rival)", caption = "Orange: estimate. Light blue: pointwise 95%. Navy: simultaneous 95% (132 coefficients).") + theme_research(mode = "report", legend = "none")
}
jdp_band_lookup <- function(bands, metric, log_counts = FALSE) {
  base <- if (identical(metric, "euclidean")) bands$column else sub("^n_", "n_road_", bands$column)
  data.table::data.table(
    metric = metric,
    term = if (log_counts) paste0("log1p(", base, ")") else base,
    band = bands$band,
    lower_m = bands$lower_m,
    upper_m = bands$upper_m,
    interval_rule = bands$interval_rule
  )
}
jdp_log_band_lookup <- function(bands) data.table::rbindlist(lapply(c("euclidean", "directed_road"), function(metric) jdp_band_lookup(bands, metric, log_counts = TRUE)))
jdp_repair_log_band_keys <- function(coefficients, contrasts, bands) {
  lookup <- jdp_log_band_lookup(bands)
  coefficients <- data.table::copy(coefficients); contrasts <- data.table::copy(contrasts)
  coefficients[, fuel_id := as.character(fuel_id)]; contrasts[, fuel_id := as.character(fuel_id)]
  log_rows <- coefficients[analysis_variant == "primary_log_count" & term_type == "exposure"]
  if (nrow(log_rows) != 132L) stop("Expected 132 logarithmic exposure coefficients")
  log_rows[, c("band", "lower_m", "upper_m", "interval_rule") := NULL]
  log_rows <- merge(log_rows, lookup, by = c("metric", "term"), all.x = TRUE, sort = FALSE)
  if (anyNA(log_rows[, .(band, lower_m, upper_m, interval_rule)])) stop("Logarithmic coefficient band lookup is incomplete")
  coefficients <- data.table::rbindlist(list(coefficients[!(analysis_variant == "primary_log_count" & term_type == "exposure")], log_rows), use.names = TRUE, fill = TRUE)
  if (nrow(contrasts) != 264L) stop("Expected 264 logarithmic contrasts")
  contrast_keys <- unique(log_rows[, .(analysis_variant, sample_id, fuel_id, metric, band, lower_m, upper_m, interval_rule)])[order(fuel_id, metric, band)]
  contrast_keys[, band_order := seq_len(.N), by = .(fuel_id, metric)]
  contrasts[, band_order := seq_len(.N), by = .(fuel_id, metric, initial_count)]
  contrasts[, c("band", "lower_m", "upper_m", "interval_rule") := NULL]
  contrasts <- merge(contrasts, contrast_keys, by = c("analysis_variant", "sample_id", "fuel_id", "metric", "band_order"), all.x = TRUE, sort = FALSE)
  contrasts[, band_order := NULL]
  if (nrow(contrasts) != 264L || anyNA(contrasts[, .(band, lower_m, upper_m, interval_rule)])) stop("Logarithmic contrast band lookup is incomplete")
  list(coefficients = coefficients, contrasts = contrasts)
}
jdp_validate_log_band_export <- function(coefficients, contrasts, bands) {
  lookup <- jdp_log_band_lookup(bands)
  expected_coefficients <- data.table::CJ(fuel_id = c("2101", "3201"), metric = c("euclidean", "directed_road"), term = lookup$term[lookup$metric == "euclidean"], unique = TRUE)
  expected_coefficients <- data.table::rbindlist(lapply(c("euclidean", "directed_road"), function(metric_value) data.table::CJ(fuel_id = c("2101", "3201"), metric = metric_value, term = lookup[metric == metric_value, term], unique = TRUE)))
  observed <- coefficients[analysis_variant == "primary_log_count" & term_type == "exposure", .(fuel_id = as.character(fuel_id), metric, term, band, lower_m, upper_m, interval_rule)]
  if (nrow(observed) != 132L || anyDuplicated(observed, by = c("fuel_id", "metric", "term"))) stop("Logarithmic coefficient keys are not exactly 132 unique rows")
  compared <- merge(expected_coefficients, observed, by = c("fuel_id", "metric", "term"), all.x = TRUE, sort = FALSE)
  expected_bounds <- merge(expected_coefficients, lookup, by = c("metric", "term"), all.x = TRUE, sort = FALSE)
  data.table::setorderv(compared, c("fuel_id", "metric", "term")); data.table::setorderv(expected_bounds, c("fuel_id", "metric", "term"))
  if (nrow(compared) != 132L || anyNA(compared$band) || !identical(compared[, .(band, lower_m, upper_m, interval_rule)], expected_bounds[, .(band, lower_m, upper_m, interval_rule)])) stop("Logarithmic coefficient band bounds do not match the dictionary")
  observed_contrasts <- contrasts[, .(fuel_id = as.character(fuel_id), metric, band, lower_m, upper_m, interval_rule, initial_count)]
  if (nrow(observed_contrasts) != 264L || anyDuplicated(observed_contrasts, by = c("fuel_id", "metric", "band", "initial_count")) || anyNA(observed_contrasts[, .(band, lower_m, upper_m, interval_rule)])) stop("Logarithmic contrast keys are not exactly 264 complete rows")
  expected_contrasts <- data.table::CJ(fuel_id = c("2101", "3201"), metric = c("euclidean", "directed_road"), band = bands$band, initial_count = c(0L, 5L), unique = TRUE)
  expected_contrasts <- merge(expected_contrasts, bands[, .(band, lower_m, upper_m, interval_rule)], by = "band", all.x = TRUE, sort = FALSE)
  data.table::setcolorder(expected_contrasts, names(observed_contrasts))
  observed_contrasts <- observed_contrasts[order(fuel_id, metric, band, initial_count)]
  expected_contrasts <- expected_contrasts[order(fuel_id, metric, band, initial_count)]
  if (!identical(observed_contrasts, expected_contrasts)) stop("Logarithmic contrast band bounds do not match the dictionary")
  invisible(TRUE)
}
jdp_assert_numeric_unchanged <- function(original, corrected, keys, values, label) {
  a <- data.table::copy(original); b <- data.table::copy(corrected)
  for (key in keys) { a[, (key) := as.character(get(key))]; b[, (key) := as.character(get(key))] }
  data.table::setorderv(a, keys); data.table::setorderv(b, keys)
  if (nrow(a) != nrow(b) || !identical(a[, ..keys], b[, ..keys])) stop(label, " keys changed")
  for (value in values) if (!isTRUE(all.equal(a[[value]], b[[value]], tolerance = 0, check.attributes = FALSE))) stop(label, " numeric values changed: ", value)
  invisible(TRUE)
}
jdp_export_checkpoint_integrity <- function(record, fingerprint, mode, root) {
  identical(record$mode, mode) && identical(record$fingerprint, fingerprint) && checkpoint_integrity(record, fingerprint, record$stage, record$analysis_id, root)
}
jdp_profile_plot_export_v2 <- function(coefficients, fuel_id, fuel_label) {
  selected_fuel <- as.character(fuel_id); coefficients <- data.table::copy(coefficients); coefficients[, fuel_id := as.character(fuel_id)]
  x <- coefficients[analysis_variant == "primary_raw" & fuel_id == selected_fuel & term_type == "exposure"]
  if (nrow(x) != 66L) stop("Profile plot requires 33 bands for each metric")
  x[, metric_label := factor(metric, levels = c("euclidean", "directed_road"), labels = c("Euclidean", "Directed road"))]
  full <- copy(x)[, view := factor("Full 0–40 km", levels = c("Full 0–40 km", "0–5 km detail"))]
  detail <- copy(x[upper_m <= 5000])[, view := factor("0–5 km detail", levels = c("Full 0–40 km", "0–5 km detail"))]
  shown <- rbindlist(list(full, detail)); shown[, view := factor(view, levels = c("Full 0–40 km", "0–5 km detail"))]
  ggplot2::ggplot(shown, ggplot2::aes(x = (lower_m + upper_m) / 2000, y = estimate)) +
    ggplot2::geom_hline(yintercept = 0, colour = viz_colors[["steel"]], linewidth = 0.45) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = ci_simultaneous_low, ymax = ci_simultaneous_high), colour = viz_colors[["navy"]], width = 0, linewidth = 0.55) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = ci_pointwise_low, ymax = ci_pointwise_high), colour = viz_colors[["sky"]], width = 0, linewidth = 0.8) +
    ggplot2::geom_line(data = full, ggplot2::aes(group = metric_label), colour = viz_colors[["orange"]], linewidth = 0.85) +
    ggplot2::geom_segment(data = detail, ggplot2::aes(x = lower_m / 1000, xend = upper_m / 1000, yend = estimate), colour = viz_colors[["orange"]], linewidth = 0.8) +
    ggplot2::geom_point(data = detail, colour = viz_colors[["orange"]], size = 1.7) +
    ggplot2::facet_grid(metric_label ~ view, scales = "free_x") +
    ggplot2::labs(title = paste0("Joint distance profile: ", fuel_label), subtitle = "All 33 bands enter jointly; the two metrics use different competitor sets.", x = "Distance band (km; full-view line joins discrete band-midpoint estimates)", y = "Conditional association (cents/litre per additional rival)", caption = "Orange: discrete joins, not fitted. Blue: pointwise 95%; navy: simultaneous 95%.") +
    theme_research(mode = "report", legend = "none")
}
run_joint_distance_profile_export_v2 <- function(overwrite = FALSE) {
  required <- c("data.table", "digest", "ggplot2", "jsonlite")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Missing required packages: ", paste(missing, collapse = ", "))
  library(data.table)
  root <- normalizePath(".", winslash = "/", mustWork = TRUE); source(file.path(root, ".agents/skills/r-scientific-visualisation/assets/r_visualisation_theme.R")); source(file.path(root, "R/checkpoint_integrity.R"), local = TRUE)
  source_out <- file.path(root, "outputs/joint_distance_profile_v1"); export_out <- file.path(source_out, "export_v2"); mode <- "export_repair_v2"; manifest_path <- file.path(export_out, "manifest.json"); checkpoint_path <- file.path(export_out, "checkpoints/export_checkpoint.json")
  source_manifest_path <- file.path(source_out, "manifest.json"); source_manifest <- jsonlite::read_json(source_manifest_path, simplifyVector = FALSE)
  source_artifacts_valid <- all(vapply(source_manifest$outputs, function(item) file.exists(file.path(root, item$path)) && identical(jdp_sha256(file.path(root, item$path)), item$sha256), logical(1)))
  if (!identical(source_manifest$status, "COMPLETED_REGISTERED_EXECUTION") || !source_artifacts_valid) stop("Original D-060 saved outputs are not intact")
  source_paths <- c(coefficients = file.path(source_out, "coefficients.csv"), contrasts = file.path(source_out, "log_count_contrasts.csv"), band_dictionary = file.path(root, "outputs/distance_profile_preflight_v2/band_dictionary.csv"), source_manifest = source_manifest_path, code = file.path(root, "R/16_joint_distance_profile.R"))
  fingerprint <- digest::digest(jsonlite::toJSON(list(mode = mode, export_version = "v2", source_hashes = as.list(vapply(source_paths, jdp_sha256, character(1)))), auto_unbox = TRUE), algo = "sha256")
  if (file.exists(manifest_path) && !overwrite) {
    existing <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)
    if (identical(existing$mode, mode) && identical(existing$fingerprint, fingerprint) && file.exists(checkpoint_path) && jdp_export_checkpoint_integrity(jsonlite::read_json(checkpoint_path, simplifyVector = FALSE), fingerprint, mode, root)) return(invisible(list(output_dir = export_out, status = "already_complete")))
    stop("Existing export_v2 does not exactly match the current fingerprint")
  }
  dir.create(file.path(export_out, "figures"), recursive = TRUE, showWarnings = FALSE); dir.create(file.path(export_out, "checkpoints"), recursive = TRUE, showWarnings = FALSE); dir.create(file.path(export_out, "reproducibility"), recursive = TRUE, showWarnings = FALSE)
  original_coefficients <- fread(source_paths[["coefficients"]]); original_contrasts <- fread(source_paths[["contrasts"]]); original_contrasts[, source_export_row_id := .I]; bands <- fread(source_paths[["band_dictionary"]]); repaired <- jdp_repair_log_band_keys(original_coefficients, original_contrasts, bands)
  original_log_coefficients <- original_coefficients[analysis_variant == "primary_log_count" & term_type == "exposure"]; repaired_log_coefficients <- repaired$coefficients[analysis_variant == "primary_log_count" & term_type == "exposure"]
  jdp_assert_numeric_unchanged(original_log_coefficients, repaired_log_coefficients, c("fuel_id", "metric", "term"), c("estimate", "std_error", "statistic", "p_value", "ci_pointwise_low", "ci_pointwise_high", "ci_simultaneous_low", "ci_simultaneous_high"), "Logarithmic coefficients")
  jdp_assert_numeric_unchanged(original_contrasts, repaired$contrasts, c("source_export_row_id"), c("contrast_multiplier", "estimate", "std_error", "ci_pointwise_low", "ci_pointwise_high", "ci_simultaneous_low", "ci_simultaneous_high"), "Logarithmic contrasts")
  jdp_validate_log_band_export(repaired$coefficients, repaired$contrasts, bands)
  contrast_row_map <- repaired$contrasts[, .(source_export_row_id, fuel_id, metric, initial_count, band, lower_m, upper_m, interval_rule)]
  repaired$contrasts[, source_export_row_id := NULL]
  fwrite(repaired$coefficients, file.path(export_out, "coefficients.csv")); fwrite(repaired$contrasts, file.path(export_out, "log_count_contrasts.csv")); fwrite(contrast_row_map, file.path(export_out, "log_count_contrast_row_map.csv"))
  for (fuel in c("2101", "3201")) { label <- c("2101" = "Simple diesel", "3201" = "Simple gasoline 95")[[fuel]]; plot <- jdp_profile_plot_export_v2(repaired$coefficients, fuel, label); saveRDS(plot, file.path(export_out, "figures", paste0("primary_profile_", fuel, ".rds"))); save_research_plot(plot, file.path(export_out, "figures", paste0("primary_profile_", fuel, ".png")), width_mm = 230, height_mm = 170); save_research_plot(plot, file.path(export_out, "figures", paste0("primary_profile_", fuel, ".pdf")), width_mm = 230, height_mm = 170) }
  checks <- list(status = "PASS", mode = mode, fingerprint = fingerprint, source_artifacts_valid = source_artifacts_valid, log_exposure_coefficients = 132L, log_contrasts = 264L, log_band_bounds_complete = TRUE, numeric_values_unchanged = TRUE, original_run_preserved = TRUE)
  jsonlite::write_json(checks, file.path(export_out, "checks.json"), pretty = TRUE, auto_unbox = TRUE)
  file.copy(file.path(root, "R/16_joint_distance_profile.R"), file.path(export_out, "reproducibility/16_joint_distance_profile.R"), overwrite = TRUE); file.copy(file.path(root, "analysis/joint_distance_profile_v1.json"), file.path(export_out, "reproducibility/joint_distance_profile_v1.json"), overwrite = TRUE); file.copy(file.path(root, "tests/test_joint_distance_profile_export_repair.R"), file.path(export_out, "reproducibility/test_joint_distance_profile_export_repair.R"), overwrite = TRUE)
  artifacts <- list.files(export_out, recursive = TRUE, full.names = TRUE); artifacts <- artifacts[!dir.exists(artifacts) & !grepl("/(manifest\\.json|checkpoints/)", gsub("\\\\", "/", artifacts))]; artifact_hashes <- lapply(artifacts, function(path) list(path = substring(normalizePath(path, winslash = "/"), nchar(root) + 2L), sha256 = jdp_sha256(path)))
  manifest <- list(analysis_id = "joint_distance_profile_v1", status = "COMPLETED_EXPORT_REPAIR", registration = "D-060", mode = mode, fingerprint = fingerprint, created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), source_run = list(path = "outputs/joint_distance_profile_v1", manifest_sha256 = jdp_sha256(source_manifest_path), original_manifest_has_explicit_mode = !is.null(source_manifest$mode), original_manifest_has_explicit_fingerprint = !is.null(source_manifest$fingerprint)), source_hashes = as.list(vapply(source_paths, jdp_sha256, character(1))), outputs = artifact_hashes)
  jsonlite::write_json(manifest, manifest_path, pretty = TRUE, auto_unbox = TRUE)
  checkpoint <- list(analysis_id = "joint_distance_profile_v1", registration = "D-060", stage = "export", mode = mode, fingerprint = fingerprint, complete = TRUE, created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), artifact_hashes = artifact_hashes)
  jsonlite::write_json(checkpoint, checkpoint_path, pretty = TRUE, auto_unbox = TRUE)
  invisible(list(output_dir = export_out, status = "completed", checks = checks))
}
run_joint_distance_profile_v1 <- function(mode = c("development", "full"), overwrite = FALSE) {
  mode <- match.arg(mode)
  required <- c("arrow", "data.table", "digest", "fixest", "ggplot2", "jsonlite", "scales")
  absent_packages <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent_packages)) stop("Missing required packages: ", paste(absent_packages, collapse = ", "))
  library(data.table)
  started <- Sys.time(); root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  cfg_path <- file.path(root, "analysis/joint_distance_profile_v1.json"); code_path <- file.path(root, "R/16_joint_distance_profile.R"); test_path <- file.path(root, "tests/test_joint_distance_profile.R"); guard_path <- file.path(root, "R/checkpoint_integrity.R"); theme_path <- file.path(root, ".agents/skills/r-scientific-visualisation/assets/r_visualisation_theme.R")
  cfg <- jsonlite::read_json(cfg_path, simplifyVector = FALSE)
  if (!identical(cfg$analysis_id, "joint_distance_profile_v1") || !identical(cfg$approval_decision, "D-060") || !grepl("^REGISTERED", cfg$status)) stop("D-060 registered configuration is not active")
  source(theme_path); source(guard_path, local = TRUE)
  input_paths <- names(cfg$input_sha256); registered_hashes <- unlist(cfg$input_sha256, use.names = TRUE); resolved_inputs <- file.path(root, input_paths)
  if (!all(file.exists(resolved_inputs))) stop("A frozen D-060 input is absent")
  observed_hashes <- vapply(resolved_inputs, jdp_sha256, character(1)); names(observed_hashes) <- input_paths
  if (!identical(unname(observed_hashes), unname(registered_hashes))) stop("A frozen D-060 input hash differs from the registered configuration")
  package_versions <- vapply(required, function(pkg) as.character(utils::packageVersion(pkg)), character(1))
  fingerprint <- digest::digest(jsonlite::toJSON(list(config_sha256 = jdp_sha256(cfg_path), code_sha256 = jdp_sha256(code_path), test_sha256 = if (file.exists(test_path)) jdp_sha256(test_path) else NA_character_, guard_sha256 = jdp_sha256(guard_path), theme_sha256 = jdp_sha256(theme_path), inputs = as.list(observed_hashes), packages = as.list(package_versions), mode, development_municipalities = 100L), auto_unbox = TRUE, null = "null"), algo = "sha256")
  out_root <- file.path(root, "outputs/joint_distance_profile_v1"); out <- if (mode == "development") file.path(out_root, "development") else out_root; manifest_path <- file.path(out, "manifest.json"); checkpoint_path <- file.path(out, "checkpoints", paste0(mode, "_checkpoint.json"))
  if (file.exists(manifest_path) && !overwrite) {
    old <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)
    if (identical(old$fingerprint, fingerprint) && identical(old$status, "COMPLETED_REGISTERED_EXECUTION") && file.exists(checkpoint_path) && checkpoint_integrity(jsonlite::read_json(checkpoint_path, simplifyVector = FALSE), fingerprint, mode, cfg$analysis_id, root)) return(invisible(list(output_dir = out, status = "already_complete")))
    stop("Existing D-060 results or checkpoint do not exactly match the current fingerprint; preserve them and use a new versioned output directory after review")
  }
  dir.create(file.path(out, "covariance"), recursive = TRUE, showWarnings = FALSE); dir.create(file.path(out, "figures"), recursive = TRUE, showWarnings = FALSE); dir.create(file.path(out, "fitted_objects"), recursive = TRUE, showWarnings = FALSE); dir.create(file.path(out, "checkpoints"), recursive = TRUE, showWarnings = FALSE)
  bands <- fread(file.path(root, "outputs/distance_profile_preflight_v2/band_dictionary.csv"))
  if (nrow(bands) != 33L || anyDuplicated(bands$column)) stop("Registered 33-band dictionary is invalid")
  keys <- jdp_key_columns(); fine_columns <- bands$column; road_columns <- sub("^n_", "n_road_", fine_columns)
  parent_columns <- c(keys, "relative_price_cents", "nonmissing_price_days", "municipality", "service_area", "road_focal_eligible", "dist_es_border_m", "type_l1_current", "a_junction", "ctrl_on_carriageway", "ctrl_via_junction", "pttm06_e", "pttm06_n", "pop_ring_0_1km", "pop_ring_1_2_5km", "pop_ring_2_5_5km", "pop_ring_5_10km", "pop_ring_10_20km", "pop_ring_20_40km")
  euclid <- as.data.table(arrow::read_parquet(file.path(root, "outputs/distance_profile_preflight_v2/annual_fine_band_counts.parquet"))); road <- as.data.table(arrow::read_parquet(file.path(root, "outputs/road_distance_40km_v1/annual_road_band_counts.parquet"))); parent <- as.data.table(arrow::read_parquet(file.path(root, "outputs/distance_stage_final_v1_type/parent_features_with_type.parquet"), col_select = parent_columns))
  euclid[, fuel_id := as.character(fuel_id)]; road[, fuel_id := as.character(fuel_id)]; parent[, fuel_id := as.character(fuel_id)]
  jdp_assert_unique(euclid, keys, "Euclidean band counts"); jdp_assert_unique(road, keys, "Road band counts"); jdp_assert_unique(parent, keys, "Parent annual features"); jdp_assert_complete(euclid, c(keys, fine_columns), "Euclidean band counts"); jdp_assert_complete(road, c(keys, road_columns), "Road band counts")
  key_signature <- function(x) x[, do.call(paste, c(.SD, sep = "\r")), .SDcols = keys]
  if (!setequal(key_signature(euclid), key_signature(road))) stop("Euclidean and road annual feature keys differ")
  common_fields <- intersect(setdiff(names(euclid), c(keys, fine_columns)), setdiff(names(road), c(keys, road_columns)))
  for (field in common_fields) {
    compared <- merge(euclid[, c(keys, field), with = FALSE], road[, c(keys, field), with = FALSE], by = keys, suffixes = c("_euclid", "_road"), sort = FALSE)
    if (!jdp_same_values(compared[[paste0(field, "_euclid")]], compared[[paste0(field, "_road")]])) stop("Shared Euclidean/road field differs: ", field)
  }
  for (field in intersect(common_fields, names(parent))) {
    compared <- merge(euclid[, c(keys, field), with = FALSE], parent[, c(keys, field), with = FALSE], by = keys, suffixes = c("_bands", "_parent"), sort = FALSE)
    if (!jdp_same_values(compared[[paste0(field, "_bands")]], compared[[paste0(field, "_parent")]])) stop("Shared band/parent field differs: ", field)
  }
  features <- merge(euclid, road[, c(keys, road_columns), with = FALSE], by = keys, all = FALSE, sort = FALSE); parent_additions <- setdiff(parent_columns, names(features)); features <- merge(features, parent[, c(keys, parent_additions), with = FALSE], by = keys, all = FALSE, sort = FALSE); jdp_assert_unique(features, keys, "Joined D-060 features")
  fuels <- as.character(unlist(cfg$fuels)); years <- as.integer(unlist(cfg$years)); pop_columns <- c("pop_ring_0_1km", "pop_ring_1_2_5km", "pop_ring_2_5_5km", "pop_ring_5_10km", "pop_ring_10_20km", "pop_ring_20_40km"); fuel_labels <- c("2101" = "Simple diesel", "3201" = "Simple gasoline 95")
  required_model_columns <- c("relative_price_cents", "municipality", "service_area", "road_focal_eligible", "dist_es_border_m", "type_l1_current", "a_junction", "ctrl_on_carriageway", "ctrl_via_junction", "pttm06_e", "pttm06_n", pop_columns, fine_columns, road_columns)
  expected <- list(primary_interior = list("2101" = list(n = 14524L, sites = 2457L, municipalities = 198L), "3201" = list(n = 14687L, sites = 2449L, municipalities = 198L)), full_common = list("2101" = list(n = 17270L, municipalities = 265L), "3201" = list(n = 17447L, municipalities = 266L)))
  attrition <- list(); samples <- list()
  build_sample <- function(fuel, interior, sample_id) {
    x <- copy(features[fuel_id == fuel & year %in% years & threshold_name == "primary"]); attrition[[length(attrition) + 1L]] <<- data.table(sample_id, fuel_id = fuel, step = "registered_feature_rows", rows = nrow(x), sites = uniqueN(x$research_site_id), municipalities = uniqueN(x$municipality)); x <- x[service_area == 0L]; attrition[[length(attrition) + 1L]] <<- data.table(sample_id, fuel_id = fuel, step = "exclude_service_area_focal", rows = nrow(x), sites = uniqueN(x$research_site_id), municipalities = uniqueN(x$municipality)); x <- x[road_focal_eligible == TRUE]; attrition[[length(attrition) + 1L]] <<- data.table(sample_id, fuel_id = fuel, step = "road_focal_eligible", rows = nrow(x), sites = uniqueN(x$research_site_id), municipalities = uniqueN(x$municipality)); if (interior) x <- x[dist_es_border_m >= 40000]; attrition[[length(attrition) + 1L]] <<- data.table(sample_id, fuel_id = fuel, step = if (interior) "interior_40km_border" else "full_common_no_border_filter", rows = nrow(x), sites = uniqueN(x$research_site_id), municipalities = uniqueN(x$municipality)); jdp_assert_complete(x, required_model_columns, paste0("D-060 ", sample_id, " sample")); fixed <- jdp_fixed_effect_sample(x); x <- fixed$data; attrition[[length(attrition) + 1L]] <<- data.table(sample_id, fuel_id = fuel, step = "drop_municipality_year_singletons", rows = nrow(x), sites = uniqueN(x$research_site_id), municipalities = uniqueN(x$municipality), singleton_cells_removed = fixed$removed_cells, singleton_observations_removed = fixed$removed_observations); target <- expected[[sample_id]][[fuel]]; if (nrow(x) != target$n || uniqueN(x$municipality) != target$municipalities || (!is.null(target$sites) && uniqueN(x$research_site_id) != target$sites)) stop("Registered ", sample_id, " sample mismatch for fuel ", fuel, ": outcome completeness or attrition changed"); samples[[paste(sample_id, fuel, sep = "_")]] <<- x
  }
  for (fuel in fuels) { build_sample(fuel, TRUE, "primary_interior"); build_sample(fuel, FALSE, "full_common") }
  if (mode == "development") { development_municipalities <- sort(unique(unlist(lapply(samples[grep("primary_interior", names(samples))], function(x) x$municipality))))[seq_len(100L)]; samples <- lapply(samples, function(x) x[municipality %chin% development_municipalities]) }
  fwrite(rbindlist(attrition, use.names = TRUE, fill = TRUE), file.path(out, "sample_attrition.csv"))
  ssc_settings <- fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
  warnings <- list(); dropped <- list(); covariance_diagnostics <- list(); fit_registry <- list(); coefficients <- list(); spatial_coefficients <- list(); contrasts <- list(); tails <- list(); support <- list(); formulas <- list(); fitted_primary <- list()
  save_covariance <- function(covariance, metadata, kind) { name <- paste0(kind, "_", metadata$analysis_variant, "_", metadata$fuel_id, "_", metadata$metric, if (!is.null(metadata$grid_id)) paste0("_", metadata$grid_id) else "", ".csv"); fwrite(jdp_matrix_table(covariance), file.path(out, "covariance", name)) }
  capture_fit <- function(formula, data, metadata, exposure_terms, transformed = FALSE) {
    local_warnings <- character(); fit <- withCallingHandlers(tryCatch(fixest::feols(formula, data = data, vcov = ~municipality, ssc = ssc_settings), error = function(e) e), warning = function(w) { local_warnings <<- c(local_warnings, conditionMessage(w)); invokeRestart("muffleWarning") }); if (length(local_warnings)) warnings[[length(warnings) + 1L]] <<- cbind(metadata, data.table(warning = local_warnings)); if (inherits(fit, "error")) stop("Registered fit failed: ", conditionMessage(fit)); jdp_assert_exposure_terms(names(stats::coef(fit)), exposure_terms, transformed); if (length(fit$collin.var)) dropped[[length(dropped) + 1L]] <<- cbind(metadata, data.table(term = fit$collin.var, term_type = ifelse(fit$collin.var %chin% exposure_terms, "exposure", "control"))); cov <- jdp_covariance_result(fit, data$municipality, ssc_settings); diagnostics <- cbind(metadata, data.table(cluster_kind = "municipality", clusters = uniqueN(data$municipality), max_cluster_share = max(data[, .N, by = municipality]$N) / nrow(data), covariance_repair_required = cov$repair_required, min_eigenvalue_raw = cov$min_eigenvalue_raw, max_eigenvalue_raw = cov$max_eigenvalue_raw, numerical_tolerance = cov$numerical_tolerance, inference_certified = !cov$repair_required)); covariance_diagnostics[[length(covariance_diagnostics) + 1L]] <<- diagnostics; save_covariance(cov$used, metadata, "used"); save_covariance(cov$raw, metadata, "raw"); list(fit = fit, coefficients = jdp_coefficient_table(fit, cov$used, uniqueN(data$municipality), paste0(metadata$analysis_variant, "_132"), metadata), covariance = cov, diagnostics = diagnostics)
  }
  run_profile <- function(sample, sample_id, fuel, metric, analysis_variant, log_counts = FALSE) {
    base <- if (metric == "euclidean") fine_columns else road_columns; exposure_terms <- if (log_counts) paste0("log1p(", base, ")") else base; formula <- stats::as.formula(paste("relative_price_cents ~", paste(c(exposure_terms, "factor(type_l1_current)", "a_junction", "ctrl_on_carriageway", "ctrl_via_junction", paste0("log1p(", pop_columns, ")")), collapse = " + "), "| municipality^year")); metadata <- data.table(analysis_variant, sample_id, fuel_id = fuel, metric, log_counts, formula = paste(deparse(formula), collapse = " "), nobs = nrow(sample), sample_key_sha256 = jdp_sample_key_hash(sample)); formulas[[length(formulas) + 1L]] <<- metadata; fit <- capture_fit(formula, sample, metadata, exposure_terms, log_counts); lookup <- copy(bands)[, term := if (metric == "euclidean") column else sub("^n_", "n_road_", column)][, .(term, band, lower_m, upper_m, interval_rule)]; fit$coefficients <- merge(fit$coefficients, lookup, by = "term", all.x = TRUE, sort = FALSE); fit$coefficients[, term_type := fifelse(term %chin% exposure_terms, "exposure", "control")]; fit_registry[[length(fit_registry) + 1L]] <<- cbind(metadata, fit$diagnostics[, !names(metadata), with = FALSE], data.table(status = "estimated", dropped_terms = paste(fit$fit$collin.var, collapse = "|"))); support[[length(support) + 1L]] <<- rbindlist(lapply(base, function(term) data.table(analysis_variant, sample_id, fuel_id = fuel, metric, term, minimum = min(sample[[term]]), maximum = max(sample[[term]]), zero_share = mean(sample[[term]] == 0)))); list(result = fit, exposure_base = base)
  }
  primary_records <- list()
  for (fuel in fuels) for (metric in c("euclidean", "directed_road")) { sample <- samples[[paste("primary_interior", fuel, sep = "_")]]; primary <- run_profile(sample, "primary_interior", fuel, metric, "primary_raw"); coefficients[[length(coefficients) + 1L]] <- primary$result$coefficients; fitted_primary[[paste(fuel, metric, sep = "_")]] <- primary$result$fit; saveRDS(primary$result$fit, file.path(out, "fitted_objects", paste0("primary_raw_", fuel, "_", metric, ".rds"))); tails[[length(tails) + 1L]] <- cbind(data.table(fuel_id = fuel, metric), jdp_tail_table(primary$result$coefficients[term_type == "exposure"])); primary_records[[paste(fuel, metric, sep = "_")]] <- list(sample = sample, primary = primary) }
  for (fuel in fuels) for (metric in c("euclidean", "directed_road")) { full <- run_profile(samples[[paste("full_common", fuel, sep = "_")]], "full_common", fuel, metric, "full_common_raw"); coefficients[[length(coefficients) + 1L]] <- full$result$coefficients; logged <- run_profile(samples[[paste("primary_interior", fuel, sep = "_")]], "primary_interior", fuel, metric, "primary_log_count", TRUE); coefficients[[length(coefficients) + 1L]] <- logged$result$coefficients; for (initial_count in c(0L, 5L)) { delta <- log(initial_count + 2) - log(initial_count + 1); contrasts[[length(contrasts) + 1L]] <- logged$result$coefficients[term_type == "exposure", .(analysis_variant, sample_id, fuel_id, metric, band, lower_m, upper_m, interval_rule, initial_count, contrast = "one additional rival", contrast_multiplier = delta, estimate = estimate * delta, std_error = std_error * delta, ci_pointwise_low = ci_pointwise_low * delta, ci_pointwise_high = ci_pointwise_high * delta, ci_simultaneous_low = ci_simultaneous_low * delta, ci_simultaneous_high = ci_simultaneous_high * delta, clusters, degrees_freedom, family_id, family_size)] } }
  for (key in names(primary_records)) {
    record <- primary_records[[key]]; pieces <- strsplit(key, "_", fixed = TRUE)[[1L]]; fuel <- pieces[[1L]]; metric <- paste(pieces[-1L], collapse = "_")
    for (size_m in c(40000L, 80000L)) for (shift in list(c(0L, 0L), c(size_m / 2, 0L), c(0L, size_m / 2), c(size_m / 2, size_m / 2))) {
      grid_id <- paste0("L", size_m / 1000, "km_shift_", shift[[1L]], "_", shift[[2L]]); data <- copy(record$sample); data[, spatial_block := jdp_make_blocks(pttm06_e, pttm06_n, size_m, shift[[1L]], shift[[2L]])]; cov <- jdp_covariance_result(record$primary$result$fit, data$spatial_block, ssc_settings); block_sizes <- data[, .N, by = spatial_block]$N; metadata <- data.table(analysis_variant = "primary_raw_spatial", sample_id = "primary_interior", fuel_id = fuel, metric, log_counts = FALSE, grid_id, grid_size_m = size_m, shift_e_m = shift[[1L]], shift_n_m = shift[[2L]], formula = record$primary$result$coefficients$formula[[1L]], nobs = nrow(data), sample_key_sha256 = jdp_sample_key_hash(data)); clusters <- uniqueN(data$spatial_block); diagnostics <- cbind(metadata, data.table(cluster_kind = "spatial_block", clusters, max_cluster_share = max(block_sizes) / nrow(data), covariance_repair_required = cov$repair_required, min_eigenvalue_raw = cov$min_eigenvalue_raw, max_eigenvalue_raw = cov$max_eigenvalue_raw, numerical_tolerance = cov$numerical_tolerance, inference_certified = !cov$repair_required, diagnostic_only = clusters < 30L)); covariance_diagnostics[[length(covariance_diagnostics) + 1L]] <- diagnostics; save_covariance(cov$used, metadata, "used"); save_covariance(cov$raw, metadata, "raw"); grid_coefficients <- jdp_coefficient_table(record$primary$result$fit, cov$used, clusters, "spatial_132", metadata); lookup <- copy(bands)[, term := if (metric == "euclidean") column else sub("^n_", "n_road_", column)][, .(term, band, lower_m, upper_m, interval_rule)]; grid_coefficients <- merge(grid_coefficients, lookup, by = "term", all.x = TRUE, sort = FALSE); grid_coefficients[, term_type := fifelse(term %chin% record$primary$exposure_base, "exposure", "control")]; spatial_coefficients[[length(spatial_coefficients) + 1L]] <- grid_coefficients
    }
  }
  coefficient_table <- rbindlist(coefficients, use.names = TRUE, fill = TRUE); support_table <- rbindlist(support, use.names = TRUE, fill = TRUE); fwrite(coefficient_table, file.path(out, "coefficients.csv")); fwrite(rbindlist(fit_registry, use.names = TRUE, fill = TRUE), file.path(out, "model_registry.csv")); fwrite(rbindlist(formulas, use.names = TRUE, fill = TRUE), file.path(out, "formulas.csv")); fwrite(support_table, file.path(out, "exposure_support.csv")); fwrite(if (length(warnings)) rbindlist(warnings, use.names = TRUE, fill = TRUE) else data.table(warning = character()), file.path(out, "warnings.csv")); fwrite(if (length(dropped)) rbindlist(dropped, use.names = TRUE, fill = TRUE) else data.table(term = character(), term_type = character()), file.path(out, "dropped_terms.csv")); fwrite(rbindlist(covariance_diagnostics, use.names = TRUE, fill = TRUE), file.path(out, "covariance_diagnostics.csv")); fwrite(rbindlist(spatial_coefficients, use.names = TRUE, fill = TRUE), file.path(out, "spatial_sensitivity_coefficients.csv")); fwrite(rbindlist(contrasts, use.names = TRUE, fill = TRUE), file.path(out, "log_count_contrasts.csv")); fwrite(rbindlist(tails, use.names = TRUE, fill = TRUE), file.path(out, "tail_tolerance.csv"))
  for (fuel in fuels) { plot <- jdp_profile_plot(coefficient_table, fuel, fuel_labels[[fuel]]); saveRDS(plot, file.path(out, "figures", paste0("primary_profile_", fuel, ".rds"))); save_research_plot(plot, file.path(out, "figures", paste0("primary_profile_", fuel, ".png")), width_mm = 230, height_mm = 170); save_research_plot(plot, file.path(out, "figures", paste0("primary_profile_", fuel, ".pdf")), width_mm = 230, height_mm = 170) }
  fwrite(data.table(mode, started_utc = format(started, tz = "UTC", usetz = TRUE), completed_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs"))), file.path(out, "elapsed_times.csv")); writeLines(capture.output(sessionInfo()), file.path(out, "sessionInfo.txt")); reproducibility <- file.path(out, "reproducibility"); dir.create(reproducibility, recursive = TRUE, showWarnings = FALSE); file.copy(code_path, file.path(reproducibility, basename(code_path)), overwrite = TRUE); file.copy(cfg_path, file.path(reproducibility, basename(cfg_path)), overwrite = TRUE); file.copy(test_path, file.path(reproducibility, basename(test_path)), overwrite = TRUE)
  checks <- list(status = "PASS", mode = mode, fingerprint = fingerprint, registration = "D-060", input_hashes_match = TRUE, joined_feature_keys_unique = !anyDuplicated(features, by = keys), primary_model_cells = 4L, full_common_sensitivity_cells = 4L, log_count_sensitivity_cells = 4L, spatial_grid_covariance_cells = 32L, primary_exposure_coefficients = sum(coefficient_table$analysis_variant == "primary_raw" & coefficient_table$term_type == "exposure"), covariance_repairs_logged = sum(rbindlist(covariance_diagnostics, use.names = TRUE, fill = TRUE)$covariance_repair_required), figures_exported = all(file.exists(file.path(out, "figures", paste0("primary_profile_", fuels, ".png")))) && all(file.exists(file.path(out, "figures", paste0("primary_profile_", fuels, ".pdf")))))
  jsonlite::write_json(checks, file.path(out, "checks.json"), pretty = TRUE, auto_unbox = TRUE)
  output_files <- list.files(out, recursive = TRUE, full.names = TRUE); output_files <- output_files[!dir.exists(output_files) & !grepl("/(manifest\\.json|checkpoints/|development/)", gsub("\\\\", "/", output_files))]; artifacts <- lapply(output_files, function(path) list(path = substring(normalizePath(path, winslash = "/"), nchar(root) + 2L), sha256 = jdp_sha256(path)))
  manifest <- list(analysis_id = cfg$analysis_id, status = "COMPLETED_REGISTERED_EXECUTION", registration = "D-060", mode = mode, fingerprint = fingerprint, created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), input_hashes = as.list(observed_hashes), config_sha256 = jdp_sha256(cfg_path), code_sha256 = jdp_sha256(code_path), test_sha256 = jdp_sha256(test_path), package_versions = as.list(package_versions), ssc = list(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min"), outputs = artifacts)
  jsonlite::write_json(manifest, manifest_path, pretty = TRUE, auto_unbox = TRUE); jsonlite::write_json(list(analysis_id = cfg$analysis_id, registration = "D-060", stage = mode, mode = mode, fingerprint = fingerprint, complete = TRUE, created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), artifact_hashes = artifacts), checkpoint_path, pretty = TRUE, auto_unbox = TRUE)
  invisible(list(output_dir = out, status = "completed", checks = checks))
}
