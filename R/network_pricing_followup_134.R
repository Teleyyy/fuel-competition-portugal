# Bounded exploratory follow-up to NETWORK-PRICING-134. Run from repository root.

np134_sha256 <- function(path) digest::digest(file = path, algo = "sha256", serialize = FALSE)

np134_required_packages <- function() c("arrow", "data.table", "digest", "dplyr", "fixest", "jsonlite")

np134_key_hash <- function(x, keys) {
  z <- data.table::copy(x[, ..keys])
  data.table::setorderv(z, keys)
  digest::digest(paste(do.call(paste, c(z, sep = "\r")), collapse = "\n"), algo = "sha256", serialize = FALSE)
}

np134_assert_unique <- function(x, keys, label) {
  if (!all(keys %in% names(x)) || data.table::uniqueN(x, by = keys) != nrow(x)) stop(label, " does not have unique keys")
  invisible(TRUE)
}

np134_read_parquet_filter <- function(path, start, end, fuels, columns) {
  data.table::as.data.table(
    arrow::open_dataset(path, format = "parquet") |>
      dplyr::filter(Date >= as.Date(start), Date <= as.Date(end), FuelId %in% fuels) |>
      dplyr::select(dplyr::all_of(columns)) |>
      dplyr::collect()
  )
}

np134_band <- function(distance_m) {
  data.table::fcase(
    distance_m <= 1000, "0_1km",
    distance_m > 1000 & distance_m <= 2500, "1_2_5km",
    distance_m > 2500 & distance_m <= 5000, "2_5_5km",
    default = NA_character_
  )
}

np134_compose_pairs <- function(pairs, active, labels, origin_col, destination_col, distance_col, metric) {
  x <- data.table::copy(pairs)
  data.table::setnames(x, c(origin_col, destination_col, distance_col), c("origin", "destination", "distance_m"))
  x <- merge(x, active, by.x = "destination", by.y = "research_site_id", allow.cartesian = TRUE, sort = FALSE)
  x <- merge(x, labels[, .(research_site_id, type_l1_current)], by.x = "destination", by.y = "research_site_id", all.x = TRUE, sort = FALSE)
  x[, type_for_count := data.table::fifelse(is.na(type_l1_current) | type_l1_current == "", "unknown", as.character(type_l1_current))]
  x[, band := np134_band(distance_m)]
  x <- x[!is.na(band)]
  if (!nrow(x)) return(data.table::data.table(research_site_id = character(), fuel_id = character()))
  x[, `:=`(
    hypermarket_0_1_present = as.integer(band == "0_1km" & type_for_count == "hypermarket"),
    remaining = as.integer(!(band == "0_1km" & type_for_count == "hypermarket")),
    unknown = as.integer(type_for_count == "unknown")
  )]
  x[, .(
    hypermarket_0_1_present = as.integer(any(hypermarket_0_1_present == 1L)),
    remaining_0_1km = sum(remaining[band == "0_1km"]),
    remaining_1_2_5km = sum(remaining[band == "1_2_5km"]),
    remaining_2_5_5km = sum(remaining[band == "2_5_5km"]),
    unknown_0_1km = sum(unknown[band == "0_1km"]),
    unknown_1_2_5km = sum(unknown[band == "1_2_5km"]),
    unknown_2_5_5km = sum(unknown[band == "2_5_5km"]),
    active_rival_pairs = .N,
    metric = metric
  ), by = .(research_site_id = origin, fuel_id)]
}

np134_fill_composition_zeros <- function(x) {
  fields <- c("hypermarket_0_1_present", "remaining_0_1km", "remaining_1_2_5km", "remaining_2_5_5km",
              "unknown_0_1km", "unknown_1_2_5km", "unknown_2_5_5km", "active_rival_pairs")
  for (field in fields) x[is.na(get(field)), (field) := 0L]
  x
}

np134_model_data <- function(x, fe_kind, controls) {
  exposure <- c("hypermarket_0_1_present", "remaining_0_1km", "remaining_1_2_5km", "remaining_2_5_5km",
                "unknown_0_1km", "unknown_1_2_5km", "unknown_2_5_5km")
  rhs <- c(exposure, if (controls) c("log1p(pop_ring_0_1km)", "log1p(pop_ring_1_2_5km)", "log1p(pop_ring_2_5_5km)",
                                     "log1p(pop_ring_5_10km)", "log1p(pop_ring_10_20km)", "log1p(pop_ring_20_40km)",
                                     "service_area", "a_junction", "ctrl_on_carriageway", "ctrl_via_junction"))
  fe <- if (fe_kind == "brand_district") "brand^district" else "brand^municipality"
  list(exposure = exposure, rhs = rhs, fe = fe,
       formula = stats::as.formula(paste("mean_loo_residual_cents ~", paste(rhs, collapse = " + "), "|", fe)))
}

np134_variation <- function(x, variable, group, metadata) {
  cells <- x[, .(n = .N, minimum = min(get(variable)), maximum = max(get(variable)), sd = stats::sd(get(variable))), by = group]
  data.table::data.table(metadata,
    variable = variable, groups = nrow(cells), singleton_groups = sum(cells$n == 1L),
    contrast_groups = sum(cells$maximum > cells$minimum), min_within_range = min(cells$maximum - cells$minimum),
    max_within_range = max(cells$maximum - cells$minimum), mean_within_sd = mean(cells$sd, na.rm = TRUE))
}

np134_extract_coefficients <- function(fit, exposure, metadata, clusters) {
  tab <- as.data.frame(fixest::coeftable(fit, se = "cluster"))
  tab$term <- rownames(tab)
  out <- data.table::as.data.table(tab)
  data.table::setnames(out, names(out)[1:4], c("estimate", "std_error", "statistic", "p_value"))
  out <- out[term %chin% exposure]
  if (!nrow(out)) out <- data.table::data.table(term = character(), estimate = numeric(), std_error = numeric(), statistic = numeric(), p_value = numeric())
  degrees_freedom <- clusters - 1L
  critical_value <- stats::qt(.975, df = degrees_freedom)
  out[, `:=`(clusters = clusters, degrees_freedom = degrees_freedom, pointwise_critical = critical_value,
             ci_pointwise_low = estimate - critical_value * std_error, ci_pointwise_high = estimate + critical_value * std_error,
             p_value_reference = "two-sided municipality-cluster t, fixest SSC t.df=min")]
  cbind(metadata, out)
}

np134_fit_models <- function(x, fuel, metric, ssc) {
  sequences <- list(
    list(id = "brand_district_no_controls", fe = "brand_district", controls = FALSE),
    list(id = "brand_district_controls", fe = "brand_district", controls = TRUE),
    list(id = "brand_municipality_controls", fe = "brand_municipality", controls = TRUE)
  )
  results <- list(); formulas <- list(); diagnostics <- list(); variation <- list(); municipality <- list()
  for (spec in sequences) {
    m <- np134_model_data(x, spec$fe, spec$controls)
    dat <- data.table::copy(x)
    required <- c("mean_loo_residual_cents", "brand", "district", "municipality", m$exposure,
                  "pop_ring_0_1km", "pop_ring_1_2_5km", "pop_ring_2_5_5km", "pop_ring_5_10km", "pop_ring_10_20km", "pop_ring_20_40km",
                  "service_area", "a_junction", "ctrl_on_carriageway", "ctrl_via_junction")
    dat <- dat[stats::complete.cases(dat[, ..required])]
    if (!nrow(dat)) stop("No complete rows for ", fuel, "/", metric, "/", spec$id)
    metadata <- data.table::data.table(fuel_id = fuel, metric = metric, model_id = spec$id, fe = m$fe,
                                       controls = spec$controls, nobs_input = nrow(dat),
                                       sample_key_sha256 = np134_key_hash(dat, c("research_site_id", "fuel_id")))
    fit <- fixest::feols(m$formula, data = dat, vcov = ~municipality, ssc = ssc, fixef.rm = "none", notes = FALSE, warn = FALSE)
    coefs <- np134_extract_coefficients(fit, m$exposure, metadata, data.table::uniqueN(dat$municipality))
    results[[length(results) + 1L]] <- coefs
    formulas[[length(formulas) + 1L]] <- cbind(metadata, data.table::data.table(formula = paste(deparse(m$formula), collapse = " "),
      covariance = "clustered by municipality; fixest SSC K.adj=TRUE, K.fixef=nonnested, G.adj=TRUE, G.df=min, t.df=min"))
    diagnostics[[length(diagnostics) + 1L]] <- cbind(metadata, data.table::data.table(
      estimator_nobs = stats::nobs(fit), municipalities = data.table::uniqueN(dat$municipality),
      brand_district_cells = data.table::uniqueN(dat, by = c("brand", "district")),
      brand_municipality_cells = data.table::uniqueN(dat, by = c("brand", "municipality")),
      rhs_rank_after_fe = length(stats::coef(fit)), intended_rhs_terms = length(m$rhs),
      dropped_terms = paste(fit$collin.var, collapse = "|"), covariance_type = "municipality cluster"))
    variation[[length(variation) + 1L]] <- data.table::rbindlist(lapply(m$exposure, np134_variation, x = dat,
      group = if (spec$fe == "brand_district") c("brand", "district") else c("brand", "municipality"), metadata = metadata))
    municipality[[length(municipality) + 1L]] <- data.table::rbindlist(lapply(m$exposure, function(variable) {
      cells <- dat[, .(minimum = min(get(variable)), maximum = max(get(variable)), n = .N), by = municipality]
      cbind(metadata, data.table::data.table(variable = variable, municipalities = nrow(cells), municipalities_with_contrast = sum(cells$maximum > cells$minimum),
        minimum = min(cells$minimum), maximum = max(cells$maximum), singleton_municipalities = sum(cells$n == 1L)))
    }))
  }
  list(coefficients = data.table::rbindlist(results, fill = TRUE), formulas = data.table::rbindlist(formulas, fill = TRUE),
       diagnostics = data.table::rbindlist(diagnostics, fill = TRUE), variation = data.table::rbindlist(variation, fill = TRUE),
       municipality = data.table::rbindlist(municipality, fill = TRUE))
}

run_network_pricing_followup_134 <- function(out = "outputs/network_pricing_checks_134_followup_v3") {
  required <- np134_required_packages()
  absent <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent)) stop("Missing required packages: ", paste(absent, collapse = ", "))
  library(data.table)
  root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  out <- file.path(root, out)
  if (dir.exists(out)) stop("Output directory already exists: ", out)
  staging <- paste0(out, "_building")
  if (dir.exists(staging)) stop("Staging directory already exists: ", staging)
  dir.create(staging, recursive = TRUE)
  cfg_path <- file.path(root, "analysis/network_pricing_followup_134.json")
  cfg <- jsonlite::read_json(cfg_path, simplifyVector = TRUE)
  paths <- jsonlite::read_json(file.path(root, "analysis/ACTIVE_DATASET.json"), simplifyVector = TRUE)
  prices_path <- file.path(root, paths$prices); source_path <- file.path(root, paths$source_audit); meta_path <- file.path(root, paths$station_metadata)
  parent_path <- file.path(root, "outputs/distance_stage_final_v1_type/parent_features_with_type.parquet")
  type_path <- file.path(root, "outputs/labels/retailer_type_v0/site_retailer_type_v0.csv")
  euclid_path <- file.path(root, "data/derived/static_euclidean_pairs_v2/station_pairs_euclidean_40km.parquet")
  road_path <- file.path(root, "outputs/road_distance_40km_v1/pair_ledger.parquet")
  entry_support_path <- file.path(root, "outputs/network_pricing_checks_134_recent_final/entry_brand_week_support.csv")
  erse_support_path <- file.path(root, "outputs/network_pricing_checks_134_recent_final/erse_brand_week_support.csv")
  entry_keys_path <- file.path(root, "outputs/entry_d056_revised_133/primary_estimator_keys.csv")
  erse_keys_path <- file.path(root, "outputs/erse_adjustment_execution_v1/execution_v1/estimator_keys_primary_fuel2101.parquet")
  inputs <- c("analysis/ACTIVE_DATASET.json", "analysis/network_pricing_followup_134.json", "analysis/NETWORK_PRICING_CHECKS_134.md",
    "analysis/NETWORK_PRICING_RESULTS_134.md", "R/network_pricing_followup_134.R", "tests/test_network_pricing_followup_134.R", "tests/test_network_pricing_followup_134_output.R",
    paths$manifest, paths$prices, paths$source_audit, paths$station_metadata, "outputs/distance_stage_final_v1_type/parent_features_with_type.parquet",
    "outputs/distance_stage_final_v1_type/manifest.json", "outputs/labels/retailer_type_v0/site_retailer_type_v0.csv",
    "data/derived/static_euclidean_pairs_v2/station_pairs_euclidean_40km.parquet", "outputs/road_distance_40km_v1/pair_ledger.parquet",
    "outputs/road_distance_40km_v1/manifest.json", "outputs/network_pricing_checks_134_recent_final/manifest.json",
    "outputs/network_pricing_checks_134_recent_final/entry_brand_week_support.csv", "outputs/network_pricing_checks_134_recent_final/erse_brand_week_support.csv",
    "outputs/entry_d056_revised_133/primary_estimator_keys.csv", "outputs/entry_d056_revised_133/manifest.json",
    "outputs/erse_adjustment_execution_v1/execution_v1/estimator_keys_primary_fuel2101.parquet",
    "outputs/erse_adjustment_execution_v1/execution_v1/estimator_keys_primary_fuel3201.parquet",
    "outputs/erse_adjustment_execution_v1/execution_v1/model_ledger.csv", "analysis/erse_adjustment_execution_v1.json")
  if (!all(file.exists(file.path(root, inputs)))) stop("Required input is absent")
  fuels <- as.character(cfg$fuels)
  meta <- fread(meta_path, colClasses = c(station_id = "character", research_site_id = "character"))
  np134_assert_unique(meta, "station_id", "working_v2 station metadata")
  types <- fread(type_path, colClasses = "character")
  np134_assert_unique(types, "research_site_id", "retailer type labels")
  recent <- np134_read_parquet_filter(prices_path, cfg$outcome_window$start, cfg$outcome_window$end, fuels,
    c("research_site_id", "Date", "FuelId", "price_analysis", "source_ids", "source_price_conflict"))
  setnames(recent, c("research_site_id", "Date", "FuelId"), c("research_site_id", "date", "fuel_id"))
  recent[, `:=`(research_site_id = as.character(research_site_id), fuel_id = as.character(fuel_id), source_ids = as.character(source_ids))]
  recent <- recent[as.integer(format(date, "%u")) == 2L & !is.na(price_analysis) & !source_price_conflict]
  contributor_sets <- unique(recent[, .(source_ids)])[, .(station_id = unlist(strsplit(source_ids, "|", fixed = TRUE))), by = source_ids]
  contributor_sets <- merge(contributor_sets, meta[, .(station_id, brand = tolower(trimws(brand_norm)), district = trimws(district), municipality = trimws(municipality_norm))], by = "station_id", all.x = TRUE, sort = FALSE)
  labels <- contributor_sets[, .(source_label_complete = all(!is.na(brand) & brand != "" & !is.na(district) & district != "" & !is.na(municipality) & municipality != ""),
    brand_labels = data.table::uniqueN(brand[!is.na(brand) & brand != ""]), district_labels = data.table::uniqueN(district[!is.na(district) & district != ""]),
    municipality_labels = data.table::uniqueN(municipality[!is.na(municipality) & municipality != ""]),
    brand = if (data.table::uniqueN(brand[!is.na(brand) & brand != ""]) == 1L) first(brand[!is.na(brand) & brand != ""]) else NA_character_,
    district = if (data.table::uniqueN(district[!is.na(district) & district != ""]) == 1L) first(district[!is.na(district) & district != ""]) else NA_character_,
    municipality = if (data.table::uniqueN(municipality[!is.na(municipality) & municipality != ""]) == 1L) first(municipality[!is.na(municipality) & municipality != ""]) else NA_character_), by = source_ids]
  recent <- merge(recent, labels, by = "source_ids", all.x = TRUE, sort = FALSE)
  window_ids <- recent[, .(outcome_rows = .N, source_id_sets = uniqueN(source_ids), brands = uniqueN(brand[!is.na(brand)]),
    districts = uniqueN(district[!is.na(district)]), municipalities = uniqueN(municipality[!is.na(municipality)])), by = research_site_id]
  window_ids <- merge(window_ids, unique(recent[, .(research_site_id, source_ids, brand, district, municipality, source_label_complete)]), by = "research_site_id", all.x = TRUE, sort = FALSE)
  window_ids <- merge(window_ids, types[, .(research_site_id, type_changed_across_records)], by = "research_site_id", all.x = TRUE, sort = FALSE)
  window_ids[, type_changed_across_records := tolower(type_changed_across_records) == "true"]
  window_ids[, `:=`(reason_source_set = source_id_sets != 1L, reason_label_conflict = !source_label_complete | brands != 1L | districts != 1L | municipalities != 1L,
    reason_record_history_change = isTRUE(type_changed_across_records), reason_brand_not_target = !(brand %chin% tolower(cfg$focal_brands)))]
  window_ids[, eligible_identity := !(reason_source_set | reason_label_conflict | reason_record_history_change | reason_brand_not_target)]
  fwrite(window_ids, file.path(staging, "recent_identity_and_label_ledger.csv"))
  recent <- merge(recent, window_ids[, .(research_site_id, eligible_identity, reason_source_set, reason_label_conflict, reason_record_history_change, reason_brand_not_target)], by = "research_site_id", all.x = TRUE, sort = FALSE)
  recent <- recent[eligible_identity == TRUE]
  peer <- recent[, .(brand_sum = sum(price_analysis), brand_n = .N), by = .(brand, fuel_id, date)]
  recent <- merge(recent, peer, by = c("brand", "fuel_id", "date"), all.x = TRUE, sort = FALSE)
  recent[, loo_residual_cents := 100 * (price_analysis - (brand_sum - price_analysis) / (brand_n - 1L))]
  outcome <- recent[brand_n >= 2L, .(mean_loo_residual_cents = mean(loo_residual_cents), tuesday_observations = .N,
    observed_tuesdays = uniqueN(date), mean_leave_one_out_peers = mean(brand_n - 1L), brand = first(brand), district = first(district), municipality_metadata = first(municipality)), by = .(research_site_id, fuel_id)]
  fwrite(outcome, file.path(staging, "station_level_loo_outcomes.csv"))
  parent <- as.data.table(arrow::read_parquet(parent_path, col_select = c("research_site_id", "year", "fuel_id", "threshold_name", "municipality", "service_area", "a_junction", "ctrl_on_carriageway", "ctrl_via_junction", "pop_ring_0_1km", "pop_ring_1_2_5km", "pop_ring_2_5_5km", "pop_ring_5_10km", "pop_ring_10_20km", "pop_ring_20_40km")))
  parent <- parent[year == 2025L & threshold_name == "primary" & fuel_id %chin% fuels]
  parent[, `:=`(research_site_id = as.character(research_site_id), fuel_id = as.character(fuel_id), municipality = as.character(municipality))]
  np134_assert_unique(parent, c("research_site_id", "fuel_id"), "2025 D-060 parent features")
  active <- np134_read_parquet_filter(source_path, cfg$rival_observation_window$start, cfg$rival_observation_window$end, fuels, c("research_site_id", "Date", "FuelId"))
  setnames(active, c("research_site_id", "FuelId"), c("research_site_id", "fuel_id")); active[, `:=`(research_site_id = as.character(research_site_id), fuel_id = as.character(fuel_id))]
  active <- unique(active[, .(research_site_id, fuel_id)])
  euclid <- data.table::as.data.table(arrow::open_dataset(euclid_path, format = "parquet") |>
    dplyr::filter(euclidean_distance_m <= cfg$composition$wider_euclidean_check_m) |>
    dplyr::select(origin_research_site_id, destination_research_site_id, euclidean_distance_m) |>
    dplyr::collect())
  euclid <- np134_compose_pairs(euclid, active, types, "origin_research_site_id", "destination_research_site_id", "euclidean_distance_m", "euclidean")
  road_ledger <- data.table::as.data.table(arrow::read_parquet(road_path, col_select = c("origin", "destination", "distance_meters", "status", "fallback_used")))
  road_active <- merge(road_ledger, active, by.x = "destination", by.y = "research_site_id", allow.cartesian = TRUE, sort = FALSE)
  road_active <- merge(road_active, types[, .(research_site_id, type_l1_current)], by.x = "destination", by.y = "research_site_id", all.x = TRUE, sort = FALSE)
  road_active[, `:=`(type_for_count = data.table::fifelse(is.na(type_l1_current) | type_l1_current == "", "unknown", type_l1_current), band = np134_band(distance_meters))]
  road_counts <- road_active[status == "routed" & !fallback_used & !is.na(band), .(
    hypermarket_0_1_present = as.integer(any(band == "0_1km" & type_for_count == "hypermarket")),
    remaining_0_1km = sum(!(band == "0_1km" & type_for_count == "hypermarket") & band == "0_1km"),
    remaining_1_2_5km = sum(band == "1_2_5km"), remaining_2_5_5km = sum(band == "2_5_5km"),
    unknown_0_1km = sum(type_for_count == "unknown" & band == "0_1km"), unknown_1_2_5km = sum(type_for_count == "unknown" & band == "1_2_5km"),
    unknown_2_5_5km = sum(type_for_count == "unknown" & band == "2_5_5km"), active_rival_pairs = .N, metric = "road"), by = .(research_site_id = origin, fuel_id)]
  candidate_5 <- data.table::as.data.table(arrow::open_dataset(euclid_path, format = "parquet") |>
    dplyr::filter(euclidean_distance_m <= 5000) |>
    dplyr::select(origin_research_site_id, destination_research_site_id) |>
    dplyr::collect())
  candidate_5 <- merge(candidate_5, active, by.x = "destination_research_site_id", by.y = "research_site_id", allow.cartesian = TRUE, sort = FALSE)
  candidate_5 <- merge(candidate_5, road_ledger[, .(origin, destination, status, fallback_used)], by.x = c("origin_research_site_id", "destination_research_site_id"), by.y = c("origin", "destination"), all.x = TRUE, sort = FALSE)
  road_coverage <- candidate_5[, .(active_euclidean_candidates_5km = .N, routed_pairs = sum(status == "routed" & !fallback_used, na.rm = TRUE),
    unreachable_pairs = sum(status == "unreachable" & !fallback_used, na.rm = TRUE), unresolved_or_missing_pairs = sum(is.na(status) | status %chin% c("unresolved", "fallback") | fallback_used),
    complete_route_coverage = all(!is.na(status) & status %chin% c("routed", "unreachable") & !fallback_used)), by = .(research_site_id = origin_research_site_id, fuel_id)]
  fwrite(road_coverage, file.path(staging, "road_routing_coverage.csv"))
  base <- merge(outcome, parent, by = c("research_site_id", "fuel_id"), all = FALSE, sort = FALSE)
  base[, municipality_metadata := NULL]
  euclid_base <- np134_fill_composition_zeros(merge(base, euclid, by = c("research_site_id", "fuel_id"), all.x = TRUE, sort = FALSE))
  road_base <- np134_fill_composition_zeros(merge(base, road_counts, by = c("research_site_id", "fuel_id"), all.x = TRUE, sort = FALSE))
  euclid_road_complete <- merge(euclid_base, road_coverage[complete_route_coverage == TRUE, .(research_site_id, fuel_id)], by = c("research_site_id", "fuel_id"), all = FALSE, sort = FALSE)
  road_base <- merge(road_base, road_coverage[complete_route_coverage == TRUE, .(research_site_id, fuel_id)], by = c("research_site_id", "fuel_id"), all = FALSE, sort = FALSE)
  fwrite(euclid_base, file.path(staging, "local_level_analysis_sample_euclidean.csv"))
  fwrite(euclid_road_complete, file.path(staging, "local_level_analysis_sample_euclidean_road_complete.csv"))
  fwrite(road_base, file.path(staging, "local_level_analysis_sample_road.csv"))
  broad <- data.table::as.data.table(arrow::open_dataset(euclid_path, format = "parquet") |>
    dplyr::filter(euclidean_distance_m <= cfg$composition$wider_euclidean_check_m) |>
    dplyr::select(origin_research_site_id, destination_research_site_id, euclidean_distance_m) |>
    dplyr::collect())
  broad <- merge(broad, active, by.x = "destination_research_site_id", by.y = "research_site_id", allow.cartesian = TRUE, sort = FALSE)
  broad <- merge(broad, types[, .(research_site_id, type_l1_current)], by.x = "destination_research_site_id", by.y = "research_site_id", all.x = TRUE, sort = FALSE)
  broad[, type_for_count := data.table::fifelse(is.na(type_l1_current) | type_l1_current == "", "unknown", type_l1_current)]
  broad_check <- broad[, .(active_candidates_0_10km = .N, unknown_type_candidates_0_10km = sum(type_for_count == "unknown"),
    hypermarket_candidates_0_10km = sum(type_for_count == "hypermarket")), by = .(research_site_id = origin_research_site_id, fuel_id)]
  broader_output <- merge(euclid_base[, .(research_site_id, fuel_id)], broad_check, by.x = c("research_site_id", "fuel_id"), by.y = c("research_site_id", "fuel_id"), all.x = TRUE)
  broader_output[is.na(active_candidates_0_10km), c("active_candidates_0_10km", "unknown_type_candidates_0_10km", "hypermarket_candidates_0_10km") := 0L]
  fwrite(broader_output, file.path(staging, "broader_euclidean_10km_composition_check.csv"))
  ssc <- fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
  all_results <- list(); all_formulas <- list(); all_diagnostics <- list(); all_variation <- list(); all_municipality <- list()
  metric_data <- list(euclidean = euclid_base, euclidean_road_complete = euclid_road_complete, road = road_base)
  for (metric in names(metric_data)) for (fuel in fuels) {
    z <- metric_data[[metric]][fuel_id == fuel]
    fit <- np134_fit_models(z, fuel, metric, ssc)
    all_results[[length(all_results) + 1L]] <- fit$coefficients; all_formulas[[length(all_formulas) + 1L]] <- fit$formulas
    all_diagnostics[[length(all_diagnostics) + 1L]] <- fit$diagnostics; all_variation[[length(all_variation) + 1L]] <- fit$variation; all_municipality[[length(all_municipality) + 1L]] <- fit$municipality
  }
  fwrite(rbindlist(all_results, fill = TRUE), file.path(staging, "local_level_model_coefficients.csv"))
  fwrite(rbindlist(all_formulas, fill = TRUE), file.path(staging, "local_level_model_formulas.csv"))
  fwrite(rbindlist(all_diagnostics, fill = TRUE), file.path(staging, "local_level_model_diagnostics.csv"))
  fwrite(rbindlist(all_variation, fill = TRUE), file.path(staging, "within_fixed_effect_variation.csv"))
  fwrite(rbindlist(all_municipality, fill = TRUE), file.path(staging, "municipality_contrast_and_cluster_support.csv"))
  entry_support <- fread(entry_support_path, colClasses = c(event_id = "character", FuelId = "character"))
  entry_keys <- fread(entry_keys_path, colClasses = c(event_id = "character", FuelId = "character", research_site_id = "character"))
  entry_gate <- entry_support[, .(event_id, fuel_id = FuelId, stored_keys, labelled_keys, paired_pre, paired_post, shared_brands, directly_comparable_keys)]
  entry_gate[, `:=`(key_table_unique = !anyDuplicated(entry_keys, by = c("event_id", "FuelId", "research_site_id", "week", "near", "post")),
    historical_brand_gate = "BLOCKED_CURRENT_DGEG_LABEL_IS_NOT_HISTORICAL_BRAND_INTERVAL",
    status = "NOT_RUN", baseline_formula = "price ~ near:post | research_site_id + week (saved stage 133)",
    alternative_formula = "price ~ near:post | research_site_id + event_id^brand^week (not fitted)" )]
  fwrite(entry_gate, file.path(staging, "opening_brand_week_sensitivity_gate.csv"))
  erse_support <- fread(erse_support_path)
  erse_primary_keys <- as.data.table(arrow::read_parquet(erse_keys_path))
  np134_assert_unique(erse_primary_keys, c("fuel_id", "research_site_id", "week"), "saved D-065 2101 primary estimator keys")
  erse_gate <- erse_support[, .(fuel_id = as.character(fuel_id), available_keys, labelled_keys, n_weeks, brand_weeks, varying_density_cells, keys_in_varying_cells, within_brand_week_variance)]
  erse_gate[, `:=`(saved_primary_key_table_unique = TRUE, historical_brand_gate = "BLOCKED_CURRENT_DGEG_LABEL_IS_NOT_HISTORICAL_BRAND_INTERVAL",
    status = "NOT_RUN", baseline_formula = "price_change_cents ~ count × registered cost/tax terms | research_site_id + week (saved D-065)",
    alternative_formula = "price_change_cents ~ count × registered cost/tax terms | research_site_id + brand^week (not fitted; only cost interactions would remain identified)" )]
  fwrite(erse_gate, file.path(staging, "erse_brand_week_sensitivity_gate.csv"))
  fwrite(data.table::data.table(component = c("H2 reproduction", "time/minute reporting diagnostic"), status = c("INDEPENDENT_VARIANT_NO_REPRODUCIBLE_H2_SOURCE_FOUND", "NOT_RUN"),
    explanation = c("No H2 specification, input definition or historical-brand source was found in the repository search; local-level work is labelled an independent exploratory variant.", "Optional diagnostic intentionally not added; no search over synchronisation variants.")), file.path(staging, "scope_and_nonexecution_register.csv"))
  dir.create(file.path(staging, "reproducibility"))
  file.copy(c(cfg_path, file.path(root, "R/network_pricing_followup_134.R"), file.path(root, "tests/test_network_pricing_followup_134.R"), file.path(root, "tests/test_network_pricing_followup_134_output.R")), file.path(staging, "reproducibility"), overwrite = TRUE)
  writeLines(capture.output(sessionInfo()), file.path(staging, "sessionInfo.txt"))
  package_versions <- vapply(required, function(pkg) as.character(utils::packageVersion(pkg)), character(1))
  output_paths <- list.files(staging, recursive = TRUE, full.names = TRUE)
  output_paths <- output_paths[!grepl("manifest.json$", output_paths)]
  output_hashes <- setNames(vapply(output_paths, np134_sha256, character(1)), gsub("\\\\", "/", substring(output_paths, nchar(staging) + 2L)))
  manifest <- list(analysis_id = cfg$analysis_id, status = "COMPLETE_EXPLORATORY_INDEPENDENT_VARIANT", parent_stage = cfg$parent_stage,
    reproduce = "source('R/network_pricing_followup_134.R'); source('tests/test_network_pricing_followup_134.R'); run_network_pricing_followup_134('outputs/network_pricing_checks_134_followup_reproduction')",
    input_sha256 = as.list(setNames(vapply(file.path(root, inputs), np134_sha256, character(1)), inputs)),
    package_versions = as.list(package_versions),
    formulas = list(local_level = "mean_loo_residual_cents ~ local composition + optional controls | brand^district or brand^municipality", erse_brand_week = "not fitted: blocked historical-brand gate", opening_brand_week = "not fitted: blocked historical-brand gate"),
    checks = list(recent_identity_eligible_sites = uniqueN(window_ids[eligible_identity == TRUE]$research_site_id), station_outcomes = nrow(outcome),
      road_complete_site_fuel_rows = nrow(road_base), entry_key_rows = nrow(entry_keys), erse_2101_primary_key_rows = nrow(erse_primary_keys)),
    output_sha256 = as.list(output_hashes))
  jsonlite::write_json(manifest, file.path(staging, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
  file.rename(staging, out)
  invisible(list(output_dir = out, checks = manifest$checks))
}
