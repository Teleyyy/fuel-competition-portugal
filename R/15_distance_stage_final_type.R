# Registered retailer-type addendum (D-054). Source via R/14_distance_stage_final.R.

run_distance_stage_final_type <- function(stage = c("preflight", "T2", "T3", "T4", "S_type_l2", "S_type_record_year", "T5", "composition", "assemble"), fuel_id = NULL, radius_km = NULL, overwrite = FALSE) {
  stage <- match.arg(stage)
  required <- c("arrow", "data.table", "digest", "fixest", "jsonlite")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Missing required packages: ", paste(missing, collapse = ", "))
  library(data.table)
  library(fixest)

  root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  cfg_path <- file.path(root, "analysis/distance_stage_final_v1_type.json")
  cfg <- jsonlite::fromJSON(cfg_path, simplifyVector = FALSE)
  if (!grepl("^REGISTERED", cfg$status)) stop("D-054 registration is not active")
  sha <- function(path) digest::digest(file = path, algo = "sha256")
  radii <- as.numeric(unlist(cfg$scope$radii_km))
  fuels <- as.character(unlist(cfg$scope$fuels))
  sensitivity_fuels <- as.character(unlist(cfg$scope$primary_fuels_for_S))
  if (stage %chin% c("T2", "T3", "T4", "T5", "S_type_l2", "S_type_record_year", "composition") && (is.null(fuel_id) || length(fuel_id) != 1L || !as.character(fuel_id) %chin% fuels)) stop("Selected stage requires one registered fuel_id")
  if (stage %chin% c("S_type_l2", "S_type_record_year") && !as.character(fuel_id) %chin% sensitivity_fuels) stop("Type sensitivities are registered for 2101 and 3201 only")
  if (stage == "T5" && (is.null(radius_km) || length(radius_km) != 1L || !isTRUE(as.numeric(radius_km) %in% radii))) stop("T5 requires one registered radius")
  if (!is.null(fuel_id)) fuel_id <- as.character(fuel_id)
  if (!is.null(radius_km)) radius_km <- as.numeric(radius_km)

  out <- file.path(root, "outputs/distance_stage_final_v1_type")
  checkpoint_dir <- file.path(out, "checkpoints")
  dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)
  write_csv <- function(x, name) fwrite(x, file.path(out, name))
  radius_tag <- function(radius) gsub("\\.", "_", radius)
  ssc_settings <- fixest::ssc(adj = TRUE, cluster.adj = TRUE, cluster.df = "min", t.df = "min")
  parent_dir <- file.path(root, "outputs/distance_stage_final_v1/full")

  label_paths <- c(
    retailer_type_site = cfg$inputs$retailer_type_site$path,
    retailer_type_site_year = cfg$inputs$retailer_type_site_year$path,
    taxonomy = cfg$inputs$taxonomy$path,
    parent_feature_table = cfg$inputs$parent_feature_table$path,
    parent_manifest = cfg$inputs$parent_manifest$path
  )
  label_hashes <- c(
    retailer_type_site = cfg$inputs$retailer_type_site$sha256,
    retailer_type_site_year = cfg$inputs$retailer_type_site_year$sha256,
    taxonomy = cfg$inputs$taxonomy$sha256,
    parent_feature_table = cfg$inputs$parent_feature_table$sha256,
    parent_manifest = cfg$inputs$parent_manifest$sha256
  )
  resolved_inputs <- file.path(root, label_paths)
  if (!all(file.exists(resolved_inputs))) stop("A registered D-054 input is absent")
  observed_hashes <- vapply(resolved_inputs, sha, character(1))
  if (!identical(unname(observed_hashes), unname(label_hashes))) stop("Registered D-054 input hash mismatch")
  label_manifest <- jsonlite::read_json(file.path(root, cfg$inputs$retailer_type_site$manifest), simplifyVector = FALSE)
  metadata_path <- file.path(root, label_manifest$inputs$working_v2_station_metadata$path)
  if (!file.exists(metadata_path) || !identical(sha(metadata_path), label_manifest$inputs$working_v2_station_metadata$sha256)) stop("working_v2 station metadata differs from retailer-label manifest; rebuild labels before D-054")
  parent_manifest <- jsonlite::read_json(file.path(root, cfg$inputs$parent_manifest$path), simplifyVector = FALSE)
  if (!identical(parent_manifest$analysis_id, "distance_stage_final_v1") || !identical(parent_manifest$status, "COMPLETED_REGISTERED_EXECUTION")) stop("Parent final-run manifest is incompatible")
  parent_outputs_pass <- all(vapply(parent_manifest$outputs, function(x) file.exists(file.path(root, x$path)) && identical(sha(file.path(root, x$path)), x$sha256), logical(1)))
  if (!parent_outputs_pass) stop("A registered parent output hash differs; parent artifacts must remain immutable")

  fingerprint <- digest::digest(jsonlite::toJSON(list(
    config = sha(cfg_path), code = sha(file.path(root, "R/15_distance_stage_final_type.R")), guard = sha(file.path(root, "R/checkpoint_integrity.R")),
    inputs = as.list(observed_hashes), label_manifest = sha(file.path(root, cfg$inputs$retailer_type_site$manifest)), parent_outputs = vapply(parent_manifest$outputs, `[[`, character(1), "sha256")
  ), auto_unbox = TRUE), algo = "sha256")
  source(file.path(root, "R/checkpoint_integrity.R"), local = TRUE)
  checkpoint_path <- function(name) file.path(checkpoint_dir, paste0(name, "_checkpoint.json"))
  checkpoint_complete <- function(name) {
    path <- checkpoint_path(name)
    if (!file.exists(path)) return(FALSE)
    checkpoint_integrity(jsonlite::read_json(path, simplifyVector = FALSE), fingerprint, name, cfg$analysis_id, root)
  }
  write_checkpoint <- function(name, files, extras = list()) {
    files <- files[file.exists(files) & !dir.exists(files)]
    if (!length(files)) stop("Cannot certify an empty D-054 checkpoint")
    artifacts <- lapply(files, function(path) list(path = substring(normalizePath(path, winslash = "/"), nchar(root) + 2L), sha256 = sha(path)))
    jsonlite::write_json(c(list(analysis_id = cfg$analysis_id, registration = "D-054", stage = name, complete = TRUE, created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), fingerprint = fingerprint, artifact_hashes = artifacts), extras), checkpoint_path(name), pretty = TRUE, auto_unbox = TRUE)
  }
  invalidate_checkpoint <- function(name) {
    files <- list.files(checkpoint_dir, pattern = paste0("^", name, "(_|\\.)"), full.names = TRUE)
    if (length(files)) unlink(files, force = TRUE)
  }
  fixed_effect_sample <- function(data) {
    groups <- data[, .N, by = .(municipality, year)]
    shared <- merge(data, groups, by = c("municipality", "year"), all.x = TRUE, sort = FALSE)
    list(data = shared[N >= 2L][, N := NULL], removed_cells = sum(groups$N == 1L), removed_observations = sum(groups[N == 1L, N]))
  }
  sample_key_hash <- function(data) digest::digest(paste(do.call(paste, c(data[order(research_site_id, year), .(research_site_id, year, fuel_id, threshold_name)], sep = "\r")), collapse = "\n"), algo = "sha256")
  feature_path <- file.path(out, "parent_features_with_type.parquet")
  read_features <- function() {
    if (!checkpoint_complete("preflight") || !file.exists(feature_path)) stop("Run D-054 preflight first")
    as.data.table(arrow::read_parquet(feature_path))
  }
  parent_results <- fread(file.path(parent_dir, "final_model_results.csv")); parent_results[, fuel_id := as.character(fuel_id)]
  parent_registry <- fread(file.path(parent_dir, "model_registry.csv")); parent_registry[, fuel_id := as.character(fuel_id)]

  if (stage == "preflight") {
    if (checkpoint_complete("preflight") && !overwrite) return(invisible(list(output_dir = out, status = "already_complete")))
    if (overwrite) invalidate_checkpoint("preflight")
    type_site <- fread(file.path(root, cfg$inputs$retailer_type_site$path))
    type_year <- fread(file.path(root, cfg$inputs$retailer_type_site_year$path))
    features <- fread(file.path(root, cfg$inputs$parent_feature_table$path)); features[, fuel_id := as.character(fuel_id)]
    if (anyDuplicated(type_site, by = "research_site_id") || anyDuplicated(type_year, by = c("research_site_id", "year")) || anyDuplicated(features, by = c("research_site_id", "year", "fuel_id", "threshold_name"))) stop("D-054 join key is not unique")
    joined <- merge(features, type_site[, .(research_site_id, type_l1_current, type_l2_current)], by = "research_site_id", all.x = TRUE, sort = FALSE)
    joined <- merge(joined, type_year[, .(research_site_id, year, type_l1_record_year)], by = c("research_site_id", "year"), all.x = TRUE, sort = FALSE)
    primary <- joined[threshold_name == "primary" & year %in% 2019:2025]
    if (anyNA(primary$type_l1_current) || anyNA(primary$type_l2_current) || anyNA(primary$type_l1_record_year)) stop("D-054 retailer-type join is incomplete")
    joined[, `:=`(
      type_l1_current = factor(type_l1_current, levels = c("oil_major", "hypermarket", "independent", "generic")),
      type_l2_current = factor(type_l2_current, levels = c("oil_major", "hypermarket", "independent_chain", "local_independent", "low_cost_automated", "generic")),
      type_l1_record_year = factor(type_l1_record_year, levels = c("oil_major", "hypermarket", "independent", "generic"))
    )]
    arrow::write_parquet(joined, feature_path)
    join_diagnostics <- primary[, .(feature_rows = .N, sites = uniqueN(research_site_id), missing_current_l1 = sum(is.na(type_l1_current)), missing_current_l2 = sum(is.na(type_l2_current)), missing_record_year_l1 = sum(is.na(type_l1_record_year))), by = .(fuel_id)]
    type_counts <- primary[, .N, by = .(fuel_id, type_l1_current)][order(fuel_id, type_l1_current)]
    preflight_checks <- rbindlist(list(
      data.table(check = "registered_input_hashes_match", passed = identical(unname(observed_hashes), unname(label_hashes)), detail = "D-054 inputs"),
      data.table(check = "label_metadata_hash_matches", passed = identical(sha(metadata_path), label_manifest$inputs$working_v2_station_metadata$sha256), detail = "working_v2 station_metadata"),
      data.table(check = "parent_outputs_hash_match", passed = parent_outputs_pass, detail = "all parent manifest outputs"),
      data.table(check = "join_keys_unique", passed = !anyDuplicated(type_site, by = "research_site_id") && !anyDuplicated(type_year, by = c("research_site_id", "year")), detail = "site and site-year labels"),
      data.table(check = "primary_type_coverage_complete", passed = !anyNA(primary$type_l1_current) && !anyNA(primary$type_l2_current) && !anyNA(primary$type_l1_record_year), detail = paste(nrow(primary), "primary feature rows"))
    ))
    write_csv(join_diagnostics, "diagnostics_type_join.csv"); write_csv(type_counts, "diagnostics_type_counts.csv"); write_csv(preflight_checks, "preflight_checks.csv")
    write_checkpoint("preflight", file.path(out, c("parent_features_with_type.parquet", "diagnostics_type_join.csv", "diagnostics_type_counts.csv", "preflight_checks.csv")), list(primary_feature_rows = nrow(primary)))
    return(invisible(list(output_dir = out, status = "preflight_complete")))
  }

  fit_stage <- function(stage_name, selected_fuel, type_column, block_ids) {
    features <- read_features()
    raw <- features[fuel_id == selected_fuel & threshold_name == "primary" & year %in% 2019:2025]
    output <- list(); registry <- list(); warnings <- list(); dropped <- list(); failures <- list()
    fit_one <- function(data, formula, metadata, expected_parent) {
      info <- fixed_effect_sample(data); sample <- info$data; sample_hash <- sample_key_hash(sample)
      if (nrow(expected_parent) != 1L || !identical(sample_hash, expected_parent$sample_key_sha256) || nrow(sample) != expected_parent$nobs) stop("D-054 sample differs from immutable parent cell")
      fit <- withCallingHandlers(tryCatch(fixest::feols(formula, data = sample, vcov = ~municipality, ssc = ssc_settings), error = function(e) e), warning = function(w) { warnings[[length(warnings) + 1L]] <<- cbind(copy(metadata), data.table(warning = conditionMessage(w))); invokeRestart("muffleWarning") })
      record <- cbind(copy(metadata), data.table(nobs = if (inherits(fit, "error")) NA_integer_ else stats::nobs(fit), parent_nobs = expected_parent$nobs, sample_key_sha256 = sample_hash, parent_sample_key_sha256 = expected_parent$sample_key_sha256, clusters = uniqueN(sample$municipality), singleton_observations_removed = info$removed_observations, status = if (inherits(fit, "error")) "error" else "estimated", dropped_terms = if (inherits(fit, "error")) NA_character_ else paste(fit$collin.var, collapse = "|"), error = if (inherits(fit, "error")) conditionMessage(fit) else NA_character_))
      registry[[length(registry) + 1L]] <<- record
      if (inherits(fit, "error")) { failures[[length(failures) + 1L]] <<- record; return() }
      if (nzchar(record$dropped_terms)) dropped[[length(dropped) + 1L]] <<- record
      ct <- as.data.table(fixest::coeftable(fit), keep.rownames = "term"); ci <- as.data.table(stats::confint(fit), keep.rownames = "term"); setnames(ci, names(ci)[2:3], c("ci_low", "ci_high")); result <- merge(ct, ci, by = "term", all.x = TRUE, sort = FALSE); setnames(result, names(result)[2:5], c("estimate", "std_error", "statistic", "p_value")); output[[length(output) + 1L]] <<- cbind(record[, !"error", with = FALSE], result)
    }
    for (radius in radii) {
      tag <- radius_tag(radius); pop <- paste0("pop_radius_", tag, "km")
      for (block_id in block_ids) {
        data <- copy(raw)
        if (block_id == "B2") { data <- data[service_area == 0L]; data[, `:=`(exposure = get(paste0("n_main_radius_", tag, "km")), pop_r = get(pop))]; models <- c(M2a0 = "relative_price_cents ~ log1p(exposure) + a_junction + ctrl_on_carriageway + ctrl_via_junction + TYPE | municipality^year", M2a = "relative_price_cents ~ log1p(exposure) + log1p(pop_r) + a_junction + ctrl_on_carriageway + ctrl_via_junction + TYPE | municipality^year", M2b = "relative_price_cents ~ log1p(exposure) + log1p(pop_r) + a_junction + ctrl_on_carriageway + ctrl_via_junction + i(degurba_l1_for_model, ref = 'rural') + log1p(exposure):i(degurba_l1_for_model, ref = 'rural') + TYPE | municipality^year") }
        if (block_id == "B3") { data <- data[road_focal_eligible == TRUE]; data[, `:=`(exposure = get(paste0("n_road_radius_", tag, "km")), pop_r = get(pop))]; models <- c(M1a = "relative_price_cents ~ log1p(exposure) + TYPE | municipality^year", M1b = "relative_price_cents ~ log1p(exposure) + log1p(pop_r) + TYPE | municipality^year") }
        if (block_id == "B4") { data <- data[service_area == 0L & road_focal_eligible == TRUE]; data[, `:=`(exposure = get(paste0("n_road_main_radius_", tag, "km")), pop_r = get(pop))]; models <- c(M1c0 = "relative_price_cents ~ log1p(exposure) + a_junction + ctrl_on_carriageway + ctrl_via_junction + TYPE | municipality^year", M1c = "relative_price_cents ~ log1p(exposure) + log1p(pop_r) + a_junction + ctrl_on_carriageway + ctrl_via_junction + TYPE | municipality^year") }
        for (model_id in names(models)) {
          parent_block <- block_id; model_id_value <- model_id; expected <- parent_registry[block == parent_block & model_id == model_id_value & fuel_id == selected_fuel & threshold_name == "primary" & period_id == "full_years_2019_2025" & radius_km == radius & robustness_id == "main" & (is.na(road_variant) | road_variant == "" | road_variant == "direct")]
          formula <- as.formula(sub("TYPE", type_column, models[[model_id]], fixed = TRUE))
          metadata <- data.table(stage = stage_name, block = block_id, model_id, fuel_id = selected_fuel, radius_km = radius, threshold_name = "primary", period_id = "full_years_2019_2025", robustness_id = "main", type_control = type_column, formula = paste(deparse(formula), collapse = " "))
          fit_one(data, formula, metadata, expected)
        }
      }
    }
    list(results = rbindlist(output, use.names = TRUE, fill = TRUE), registry = rbindlist(registry, use.names = TRUE, fill = TRUE), warnings = if (length(warnings)) rbindlist(warnings, use.names = TRUE, fill = TRUE) else data.table(warning = character()), dropped = if (length(dropped)) rbindlist(dropped, use.names = TRUE, fill = TRUE) else data.table(dropped_terms = character()), failures = if (length(failures)) rbindlist(failures, use.names = TRUE, fill = TRUE) else data.table(error = character()))
  }

  if (stage %chin% c("T2", "T3", "T4", "S_type_l2", "S_type_record_year")) {
    checkpoint_name <- paste0(stage, "_", fuel_id)
    if (checkpoint_complete(checkpoint_name) && !overwrite) return(invisible(list(output_dir = out, status = "already_complete")))
    if (overwrite) invalidate_checkpoint(checkpoint_name)
    blocks <- if (stage == "T2") "B2" else if (stage == "T3") "B3" else if (stage == "T4") "B4" else c("B3", "B4")
    type_column <- if (stage == "S_type_l2") "type_l2_current" else if (stage == "S_type_record_year") "type_l1_record_year" else "type_l1_current"
    fitted <- fit_stage(stage, fuel_id, type_column, blocks)
    expected_cells <- if (stage == "T2") 21L else if (stage %chin% c("T3", "T4")) 14L else 28L
    if (nrow(fitted$registry) != expected_cells || any(fitted$registry$status != "estimated")) stop("D-054 registered model cell failed: ", nrow(fitted$registry), " of ", expected_cells, "; statuses ", paste(paste(names(table(fitted$registry$status)), as.integer(table(fitted$registry$status)), sep = "="), collapse = "|"), "; first error: ", if (nrow(fitted$failures)) fitted$failures$error[[1L]] else "none")
    prefix <- file.path(checkpoint_dir, checkpoint_name)
    fwrite(fitted$results, paste0(prefix, "_results.csv")); fwrite(fitted$registry, paste0(prefix, "_registry.csv")); fwrite(fitted$warnings, paste0(prefix, "_warnings.csv")); fwrite(fitted$dropped, paste0(prefix, "_dropped.csv")); fwrite(fitted$failures, paste0(prefix, "_failures.csv"))
    write_checkpoint(checkpoint_name, c(paste0(prefix, c("_results.csv", "_registry.csv", "_warnings.csv", "_dropped.csv", "_failures.csv"))), list(model_cells = nrow(fitted$registry)))
    return(invisible(list(output_dir = out, stage = stage, fuel_id = fuel_id, results = fitted$results)))
  }

  if (stage == "T5") {
    checkpoint_name <- paste0("T5_", fuel_id, "_", radius_tag(radius_km), "km")
    if (checkpoint_complete(checkpoint_name) && !overwrite) return(invisible(list(output_dir = out, status = "already_complete")))
    if (overwrite) invalidate_checkpoint(checkpoint_name)
    features <- read_features(); folds <- fread(file.path(parent_dir, "measure_evaluation_site_folds.csv")); parent_folds <- fread(file.path(parent_dir, "measure_evaluation_folds.csv")); selected_fuel <- fuel_id; tag <- radius_tag(radius_km)
    base <- merge(features[fuel_id == selected_fuel & threshold_name == "primary" & year %in% 2019:2025], folds[, .(research_site_id, fold)], by = "research_site_id", all.x = TRUE, sort = FALSE)
    base[, `:=`(n_euclid = get(paste0("n_radius_", tag, "km")), n_main = get(paste0("n_main_radius_", tag, "km")), n_road = get(paste0("n_road_radius_", tag, "km")), n_road_main = get(paste0("n_road_main_radius_", tag, "km")), pop_r = get(paste0("pop_radius_", tag, "km")))]
    variants <- list(primary_common_non_service_area = list(data = base[service_area == 0L & road_focal_eligible == TRUE], formulas = c(FE_only_type_l1 = "relative_price_cents ~ type_l1_current | municipality^year", euclid_labels_pop_type_l1 = "relative_price_cents ~ log1p(n_main) + log1p(pop_r) + a_junction + ctrl_on_carriageway + ctrl_via_junction + type_l1_current | municipality^year", road_labels_pop_type_l1 = "relative_price_cents ~ log1p(n_road_main) + log1p(pop_r) + a_junction + ctrl_on_carriageway + ctrl_via_junction + type_l1_current | municipality^year")), secondary_road_snapped_including_service_area = list(data = base[road_focal_eligible == TRUE], formulas = c(FE_only_type_l1 = "relative_price_cents ~ type_l1_current | municipality^year", euclid_pop_type_l1 = "relative_price_cents ~ log1p(n_euclid) + log1p(pop_r) + type_l1_current | municipality^year", road_pop_type_l1 = "relative_price_cents ~ log1p(n_road) + log1p(pop_r) + type_l1_current | municipality^year")))
    rows <- list(); warnings <- list(); dropped <- list()
    for (variant_name in names(variants)) for (fold_value in 1:10) {
      test_before <- variants[[variant_name]]$data[fold == fold_value]; train_raw <- variants[[variant_name]]$data[fold != fold_value]; train <- fixed_effect_sample(train_raw)$data; test <- test_before[unique(train[, .(municipality, year)]), on = .(municipality, year), nomatch = 0L]
      selected_radius <- radius_km; parent_support <- parent_folds[sample_variant == variant_name & fuel_id == selected_fuel & radius_km == selected_radius & fold == fold_value & competitor == "FE_only"]
      if (nrow(parent_support) != 1L || nrow(test) != parent_support$n_heldout || sample_key_hash(test) != parent_support$scored_sample_sha256) stop("D-054 T5 held-out sample differs from immutable parent")
      for (competitor in names(variants[[variant_name]]$formulas)) {
        fit <- withCallingHandlers(tryCatch(fixest::feols(as.formula(variants[[variant_name]]$formulas[[competitor]]), data = train, vcov = ~municipality, ssc = ssc_settings), error = function(e) e), warning = function(w) { warnings[[length(warnings) + 1L]] <<- data.table(sample_variant = variant_name, fuel_id = selected_fuel, radius_km, fold = fold_value, competitor, warning = conditionMessage(w)); invokeRestart("muffleWarning") })
        if (inherits(fit, "error")) stop("D-054 T5 fit failed: ", conditionMessage(fit)); prediction <- stats::predict(fit, newdata = test); exposure_terms <- c(euclid_labels_pop_type_l1 = "n_main", road_labels_pop_type_l1 = "n_road_main", euclid_pop_type_l1 = "n_euclid", road_pop_type_l1 = "n_road", FE_only_type_l1 = NA_character_); terms_dropped <- paste(fit$collin.var, collapse = "|"); if (!is.na(exposure_terms[[competitor]]) && exposure_terms[[competitor]] %chin% fit$collin.var) stop("D-054 T5 exposure dropped")
        if (length(prediction) != nrow(test) || any(!is.finite(prediction))) stop("D-054 T5 prediction failed")
        rows[[length(rows) + 1L]] <- data.table(sample_variant = variant_name, fuel_id = selected_fuel, radius_km, fold = fold_value, competitor, type_control = "with_type_l1_current", n_test_before_fe = nrow(test_before), n_heldout = nrow(test), n_excluded_no_fe = nrow(test_before) - nrow(test), excluded_no_fe_share = 1 - nrow(test) / nrow(test_before), n_train_raw = nrow(train_raw), n_train_estimation = nrow(train), scored_sample_sha256 = sample_key_hash(test), dropped_terms = terms_dropped, SSE = sum((test$relative_price_cents - prediction)^2), RMSE = sqrt(mean((test$relative_price_cents - prediction)^2)))
        if (nzchar(terms_dropped)) dropped[[length(dropped) + 1L]] <- rows[[length(rows)]]
      }
    }
    result <- rbindlist(rows); if (nrow(result) != 60L || any(!is.finite(result$RMSE))) stop("D-054 T5 cell completion failed")
    prefix <- file.path(checkpoint_dir, checkpoint_name); fwrite(result, paste0(prefix, "_folds.csv")); fwrite(if (length(warnings)) rbindlist(warnings) else data.table(warning = character()), paste0(prefix, "_warnings.csv")); fwrite(if (length(dropped)) rbindlist(dropped) else data.table(dropped_terms = character()), paste0(prefix, "_dropped.csv")); write_checkpoint(checkpoint_name, c(paste0(prefix, c("_folds.csv", "_warnings.csv", "_dropped.csv"))), list(fold_rows = nrow(result)))
    return(invisible(list(output_dir = out, stage = stage, fuel_id = fuel_id, radius_km = radius_km)))
  }

  if (stage == "composition") {
    checkpoint_name <- paste0("composition_", fuel_id)
    if (checkpoint_complete(checkpoint_name) && !overwrite) return(invisible(list(output_dir = out, status = "already_complete")))
    if (overwrite) invalidate_checkpoint(checkpoint_name)
    features <- read_features(); selected_fuel <- fuel_id
    focal <- features[fuel_id == selected_fuel & threshold_name == "primary" & year %in% 2019:2025 & service_area == 0L & road_focal_eligible == TRUE]
    context <- fread(file.path(root, "outputs/labels/site_context_v2/site_context_v2.csv"), select = c("research_site_id", "service_area"))
    types <- fread(file.path(root, cfg$inputs$retailer_type_site$path), select = c("research_site_id", "type_l1_current", "type_l2_current"))
    destinations <- merge(context, types, by = "research_site_id", all.x = TRUE)
    if (anyNA(destinations$type_l1_current) || anyDuplicated(destinations, by = "research_site_id")) stop("Composition destinations lack unique retailer types")
    pairs_euclid <- as.data.table(arrow::read_parquet(file.path(root, "data/derived/static_euclidean_pairs_v2/station_pairs_euclidean_40km.parquet"), col_select = c("origin_research_site_id", "destination_research_site_id", "euclidean_distance_m")))
    pairs_road <- fread(file.path(root, "outputs/road_network_v1/station_pairs_road_10km_v2.csv"), select = c("origin", "destination", "road_m"))
    setnames(destinations, "research_site_id", "destination_research_site_id")
    pairs_euclid <- merge(pairs_euclid, destinations, by = "destination_research_site_id", all.x = TRUE, sort = FALSE)
    destination_road <- copy(destinations); setnames(destination_road, "destination_research_site_id", "destination")
    pairs_road <- merge(pairs_road, destination_road, by = "destination", all.x = TRUE, sort = FALSE)
    pointer <- jsonlite::read_json(file.path(root, "analysis/ACTIVE_DATASET.json"), simplifyVector = TRUE)
    dataset <- arrow::open_dataset(file.path(root, pointer$prices), format = "parquet")
    focal_rows <- list()
    for (year_value in 2019:2025) {
      observed <- dataset |>
        dplyr::filter(FuelId == selected_fuel, Date >= as.Date(sprintf("%d-01-01", year_value)), Date <= as.Date(sprintf("%d-12-31", year_value))) |>
        dplyr::select(research_site_id) |>
        dplyr::collect() |>
        as.data.table() |>
        unique()
      f <- focal[year == year_value]
      pe <- pairs_euclid[origin_research_site_id %chin% f$research_site_id & destination_research_site_id %chin% observed$research_site_id & service_area == 0L]
      pr <- pairs_road[origin %chin% f$research_site_id & destination %chin% observed$research_site_id & service_area == 0L & !is.na(road_m)]
      for (radius in radii) {
        count_categories <- function(x, origin_col) {
          x[, .(hypermarket_rivals = sum(type_l1_current == "hypermarket"), low_cost_automated_rivals = sum(type_l2_current == "low_cost_automated"), other_rivals = sum(type_l1_current != "hypermarket" & type_l2_current != "low_cost_automated")), by = origin_col]
        }
        euclid <- count_categories(pe[euclidean_distance_m <= radius * 1000], "origin_research_site_id"); setnames(euclid, "origin_research_site_id", "research_site_id")
        road <- count_categories(pr[road_m <= radius * 1000], "origin"); setnames(road, "origin", "research_site_id")
        for (measure in c("euclidean_main", "directed_road_main")) {
          counts <- if (measure == "euclidean_main") euclid else road
          x <- merge(f[, .(research_site_id, year, fuel_id, municipality, expected_total = get(if (measure == "euclidean_main") paste0("n_main_radius_", radius_tag(radius), "km") else paste0("n_road_main_radius_", radius_tag(radius), "km")))], counts, by = "research_site_id", all.x = TRUE, sort = FALSE)
          for (column in c("hypermarket_rivals", "low_cost_automated_rivals", "other_rivals")) set(x, which(is.na(x[[column]])), column, 0L)
          x[, `:=`(radius_km = radius, measure = measure, total_categorised_rivals = hypermarket_rivals + low_cost_automated_rivals + other_rivals)]
          if (any(x$total_categorised_rivals != x$expected_total)) stop("D-054 rival composition does not reproduce parent counts")
          focal_rows[[length(focal_rows) + 1L]] <- x
        }
      }
    }
    composition_focal <- rbindlist(focal_rows)
    composition_summary <- composition_focal[, .(focal_location_years = .N, mean_hypermarket_rivals = mean(hypermarket_rivals), mean_low_cost_automated_rivals = mean(low_cost_automated_rivals), mean_other_rivals = mean(other_rivals), mean_total_rivals = mean(total_categorised_rivals)), by = .(fuel_id, year, municipality, radius_km, measure)]
    focal_path <- file.path(out, paste0("rival_composition_focal_", fuel_id, ".csv")); summary_path <- file.path(out, paste0("rival_composition_municipality_year_", fuel_id, ".csv")); fwrite(composition_focal, focal_path); fwrite(composition_summary, summary_path)
    write_checkpoint(checkpoint_name, c(focal_path, summary_path), list(focal_rows = nrow(composition_focal), municipality_year_rows = nrow(composition_summary)))
    return(invisible(list(output_dir = out, stage = stage, fuel_id = fuel_id)))
  }

  if (stage == "assemble") {
    model_stages <- c(outer(c("T2", "T3", "T4"), fuels, paste, sep = "_"), outer(c("S_type_l2", "S_type_record_year"), sensitivity_fuels, paste, sep = "_"))
    t5_stages <- as.vector(outer(fuels, radii, function(fuel, radius) paste0("T5_", fuel, "_", radius_tag(radius), "km")))
    composition_stages <- paste0("composition_", fuels)
    if (!checkpoint_complete("preflight") || !all(vapply(c(model_stages, t5_stages, composition_stages), checkpoint_complete, logical(1)))) stop("All D-054 checkpoints are required before assembly")
    type_results <- rbindlist(lapply(model_stages, function(name) fread(file.path(checkpoint_dir, paste0(name, "_results.csv")))), use.names = TRUE, fill = TRUE)
    type_registry <- rbindlist(lapply(model_stages, function(name) fread(file.path(checkpoint_dir, paste0(name, "_registry.csv")))), use.names = TRUE, fill = TRUE)
    parent_selected <- parent_results[block %chin% c("B2", "B3", "B4") & threshold_name == "primary" & period_id == "full_years_2019_2025" & robustness_id == "main" & (is.na(road_variant) | road_variant == "" | road_variant == "direct")]
    parent_selected <- parent_selected[(block != "B2" | model_id %chin% c("M2a0", "M2a", "M2b")) & (block != "B3" | model_id %chin% c("M1a", "M1b")) & (block != "B4" | model_id %chin% c("M1c0", "M1c"))]
    parent_selected[, `:=`(stage = "parent", type_control = "without_type_parent", formula = NA_character_)]
    final_coefficients <- rbindlist(list(parent_selected, type_results), use.names = TRUE, fill = TRUE)
    new_t5 <- rbindlist(lapply(t5_stages, function(name) fread(file.path(checkpoint_dir, paste0(name, "_folds.csv")))), use.names = TRUE, fill = TRUE)
    parent_t5 <- fread(file.path(parent_dir, "measure_evaluation_folds.csv")); parent_t5[, type_control := "without_type_parent"]
    combined_t5 <- rbindlist(list(parent_t5, new_t5), use.names = TRUE, fill = TRUE)
    pooled <- combined_t5[, .(n_test_before_fe = sum(n_test_before_fe), n_heldout = sum(n_heldout), n_excluded_no_fe = sum(n_excluded_no_fe), excluded_no_fe_share = sum(n_excluded_no_fe) / sum(n_test_before_fe), SSE = sum(SSE), pooled_RMSE = sqrt(sum(SSE) / sum(n_heldout)), folds = uniqueN(fold)), by = .(sample_variant, fuel_id, radius_km, competitor, type_control)]
    pairwise <- rbindlist(lapply(split(combined_t5, by = c("sample_variant", "fuel_id", "radius_km"), keep.by = TRUE), function(x) {
      wide <- dcast(x, fold ~ competitor, value.var = "RMSE"); comps <- sort(setdiff(names(wide), "fold")); rbindlist(lapply(combn(comps, 2L, simplify = FALSE), function(pair) { d <- wide[[pair[[1L]]]] - wide[[pair[[2L]]]]; se <- sd(d) / sqrt(length(d)); critical <- qt(.975, length(d) - 1L); data.table(sample_variant = x$sample_variant[[1L]], fuel_id = x$fuel_id[[1L]], radius_km = x$radius_km[[1L]], competitor_a = pair[[1L]], competitor_b = pair[[2L]], difference_a_minus_b_RMSE = mean(d), standard_error = se, ci_low = mean(d) - critical * se, ci_high = mean(d) + critical * se, paired_folds = length(d), distinguishable_at_95pct = !(mean(d) - critical * se <= 0 && mean(d) + critical * se >= 0)) }))
    }), use.names = TRUE, fill = TRUE)
    warnings <- rbindlist(lapply(c(model_stages, t5_stages), function(name) { path <- file.path(checkpoint_dir, paste0(name, "_warnings.csv")); fread(path) }), use.names = TRUE, fill = TRUE)
    dropped <- rbindlist(lapply(c(model_stages, t5_stages), function(name) { path <- file.path(checkpoint_dir, paste0(name, "_dropped.csv")); fread(path) }), use.names = TRUE, fill = TRUE)
    composition_summary <- rbindlist(lapply(fuels, function(fuel) fread(file.path(out, paste0("rival_composition_municipality_year_", fuel, ".csv")))), use.names = TRUE, fill = TRUE)
    quality <- rbindlist(list(data.table(check = "registered_hashes_and_parent_outputs", passed = identical(unname(observed_hashes), unname(label_hashes)) && parent_outputs_pass, detail = "D-054 and immutable parent"), data.table(check = "type_model_cells", passed = nrow(type_registry) == 308L, detail = paste(nrow(type_registry), "of 308")), data.table(check = "type_model_samples_match_parent", passed = all(type_registry$sample_key_sha256 == type_registry$parent_sample_key_sha256) && all(type_registry$nobs == type_registry$parent_nobs), detail = "T2–T4 and sensitivities"), data.table(check = "t5_rows", passed = nrow(combined_t5) == 5040L, detail = paste(nrow(combined_t5), "of 5040")), data.table(check = "t5_finite", passed = all(is.finite(combined_t5$RMSE)), detail = "parent plus type competitors"), data.table(check = "composition_present", passed = nrow(composition_summary) > 0L, detail = "both approved measures")))
    if (any(!quality$passed)) stop("D-054 quality checks failed")
    write_csv(final_coefficients, "final_model_results.csv"); write_csv(type_registry, "model_registry_type.csv"); write_csv(combined_t5, "measure_evaluation_folds.csv"); write_csv(pooled, "measure_evaluation_summary.csv"); write_csv(pairwise, "measure_evaluation_pairwise.csv"); write_csv(warnings, "estimation_warnings.csv"); write_csv(dropped, "dropped_terms.csv"); write_csv(composition_summary, "rival_composition_municipality_year.csv"); write_csv(quality, "quality_checks.csv")
    manifest_files <- file.path(out, c("parent_features_with_type.parquet", "diagnostics_type_join.csv", "diagnostics_type_counts.csv", "preflight_checks.csv", "final_model_results.csv", "model_registry_type.csv", "measure_evaluation_folds.csv", "measure_evaluation_summary.csv", "measure_evaluation_pairwise.csv", "estimation_warnings.csv", "dropped_terms.csv", "rival_composition_municipality_year.csv", "quality_checks.csv"))
    manifest <- list(analysis_id = cfg$analysis_id, status = "COMPLETED_REGISTERED_ADDENDUM", registration = "D-054", parent_manifest_sha256 = sha(file.path(root, cfg$inputs$parent_manifest$path)), created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), config_sha256 = sha(cfg_path), code_sha256 = sha(file.path(root, "R/15_distance_stage_final_type.R")), inputs = as.list(observed_hashes), outputs = lapply(manifest_files, function(path) list(path = substring(normalizePath(path, winslash = "/"), nchar(root) + 2L), sha256 = sha(path), byte_size = file.info(path)$size)), interpretation_boundary = "Addendum controls for focal current/record retailer format; no causal or selected-model claim.")
    jsonlite::write_json(manifest, file.path(out, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
    write_checkpoint("assemble", c(manifest_files, file.path(out, "manifest.json")), list(type_model_cells = nrow(type_registry), b5_rows = nrow(combined_t5)))
    return(invisible(list(output_dir = out, status = "completed_registered_addendum")))
  }
}
