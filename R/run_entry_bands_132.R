# Frozen-band descriptive execution for ENTRY-BANDS-132.
run_entry_bands_132 <- function(out = "outputs/entry_bands_132_results") {
  for (pkg in c("data.table", "digest", "jsonlite")) {
    if (!requireNamespace(pkg, quietly = TRUE)) stop("Missing package: ", pkg)
  }
  if (file.exists(out)) stop("Output directory already exists. Use a new directory.")
  library(data.table)
  sha <- function(path) {
    con <- file(path, "rb")
    on.exit(close(con))
    digest::digest(readBin(con, "raw", n = file.size(path)), algo = "sha256", serialize = FALSE)
  }
  csv <- function(path, ...) {
    header <- names(fread(path, nrows = 0L))
    if ("event_id" %chin% header) fread(path, colClasses = c(event_id = "character"), ...) else fread(path, ...)
  }
  save <- function(x, name) fwrite(x, file.path(out, name), na = "")
  fuels <- c(2101L, 2105L, 3201L, 3400L)
  metrics <- c("distance_m", "road_m")
  no_inference <- "pooled inference withheld: event dependence has no justified reference distribution"

  frozen <- "outputs/entry_bands_132_inputs"
  paths <- c(
    input_manifest = file.path(frozen, "manifest.json"),
    panel = file.path(frozen, "band_panel.csv"),
    contrasts = file.path(frozen, "distance_contrasts.csv"),
    roster = file.path(frozen, "event_fuel_roster.csv"),
    balanced_support = file.path(frozen, "balanced_support.csv"),
    wide_support = file.path(frozen, "wide_common_event_support.csv"),
    bands_manifest = "outputs/entry_broad_131_results/manifest.json",
    components = "outputs/entry_broad_131_results/dependency_components.csv",
    broad_summary = "outputs/entry_broad_131_results/equal_event_summary.csv",
    d073_manifest = "outputs/entry_d056_revised_133/manifest.json",
    d073_membership = "outputs/entry_d056_revised_133/sensitivity_membership.csv",
    d073_summary = "outputs/entry_d056_revised_133/equal_event_summary.csv",
    d073_components = "outputs/entry_d056_revised_133/component_influence.csv",
    brand_changes = "outputs/entry_broad_131_synthesis_retry/04_brand_change_summary.csv",
    code = "R/run_entry_bands_132.R"
  )
  if (!all(file.exists(paths))) stop("Missing required path(s): ", paste(names(paths)[!file.exists(paths)], collapse = ", "))
  input_manifest <- jsonlite::fromJSON(paths[["input_manifest"]])
  for (name in names(input_manifest$outputs)) {
    stopifnot(sha(file.path(frozen, name)) == input_manifest$outputs[[name]])
  }
  bands_manifest <- jsonlite::fromJSON(paths[["bands_manifest"]])
  for (name in c("dependency_components.csv", "equal_event_summary.csv")) {
    stopifnot(sha(file.path("outputs/entry_broad_131_results", name)) == bands_manifest$outputs[[name]])
  }
  d073_manifest <- jsonlite::fromJSON(paths[["d073_manifest"]])
  d073_required <- c("sensitivity_membership.csv", "equal_event_summary.csv", "component_influence.csv")
  for (name in d073_required) {
    stopifnot(sha(file.path("outputs/entry_d056_revised_133", name)) == d073_manifest$outputs[[file.path("outputs/entry_d056_revised_133", name)]])
  }

  panel <- csv(paths[["panel"]])
  contrasts <- csv(paths[["contrasts"]])
  roster <- csv(paths[["roster"]])
  preflight <- csv(paths[["balanced_support"]])
  wide_preflight <- csv(paths[["wide_support"]])
  components <- csv(paths[["components"]])
  broad_summary <- csv(paths[["broad_summary"]])
  d073_membership <- csv(paths[["d073_membership"]])
  d073_summary <- csv(paths[["d073_summary"]])
  d073_components <- csv(paths[["d073_components"]])
  brand_changes <- fread(paths[["brand_changes"]])

  id <- c("event_id", "FuelId", "research_site_id", "week")
  stopifnot(!anyDuplicated(panel, by = id), !anyDuplicated(roster, by = c("event_id", "FuelId")),
            !anyDuplicated(contrasts, by = "spec"), nrow(contrasts) == 76L,
            all(sort(unique(panel$phase_week)) == c(-8:-1, 1:8)))
  main_keys <- roster[role_131 == "main", .(event_id, FuelId)]
  stopifnot(nrow(main_keys) == 180L, all(main_keys[, .N, by = FuelId]$N == 45L))
  complete <- panel[complete16 == TRUE]
  complete_counts <- complete[, .N, by = .(event_id, FuelId, research_site_id)]
  stopifnot(all(complete_counts$N == 16L))

  band <- function(x, lower, upper) {
    is.finite(x) & x <= upper & if (lower == 0) x >= lower else x > lower
  }
  station_change <- function(x, require_valid = FALSE) {
    if (require_valid) x <- x[price_days >= 4L & valid_pre_weeks >= 6L]
    ans <- x[, .(
      pre_eur_litre = if (any(phase == "pre")) mean(price[phase == "pre"]) else NA_real_,
      post_eur_litre = if (any(phase == "post")) mean(price[phase == "post"]) else NA_real_,
      pre_weeks = uniqueN(phase_week[phase == "pre" & is.finite(price)]),
      post_weeks = uniqueN(phase_week[phase == "post" & is.finite(price)])
    ), by = .(event_id, FuelId, research_site_id, distance_m, road_m)]
    ans[, change_cents := 100 * (post_eur_litre - pre_eur_litre)]
    ans
  }
  stations_complete <- station_change(complete)
  stations_unbalanced <- station_change(panel, require_valid = TRUE)
  stopifnot(!anyDuplicated(stations_complete, by = c("event_id", "FuelId", "research_site_id")))

  all_grid <- function(metric, dictionary) {
    merge(CJ(event_id = unique(main_keys$event_id), FuelId = fuels, unique = TRUE), main_keys,
          by = c("event_id", "FuelId"), all = FALSE, allow.cartesian = TRUE)[
            , c("metric", "spec", "family", "lower_m", "upper_m", "ref_lower_m", "ref_upper_m", "reference_in_geometry_scope") :=
              list(metric, dictionary$spec, dictionary$family, dictionary$lower_m, dictionary$upper_m,
                   dictionary$ref_lower_m, dictionary$ref_upper_m, dictionary$reference_in_geometry_scope)]
  }
  cell_estimates <- function(stations, metric, dictionary, sample_label) {
    grids <- vector("list", nrow(dictionary))
    x <- copy(stations)
    for (i in seq_len(nrow(dictionary))) {
      d <- dictionary[i]
      grid <- all_grid(metric, d)
      target <- band(x[[metric]], d$lower_m, d$upper_m)
      reference <- band(x[[metric]], d$ref_lower_m, d$ref_upper_m)
      keep <- target | reference
      arm <- fifelse(target, "target", "reference")
      arms <- x[keep, .(event_id, FuelId, research_site_id, change_cents, arm = arm[keep])]
      arm_summary <- arms[, .(stations = .N, mean_change_cents = mean(change_cents)), by = .(event_id, FuelId, arm)]
      target_summary <- arm_summary[arm == "target", .(event_id, FuelId, target_stations = stations, target_change_cents = mean_change_cents)]
      reference_summary <- arm_summary[arm == "reference", .(event_id, FuelId, reference_stations = stations, reference_change_cents = mean_change_cents)]
      z <- merge(grid, target_summary, by = c("event_id", "FuelId"), all.x = TRUE)
      z <- merge(z, reference_summary, by = c("event_id", "FuelId"), all.x = TRUE)
      z[is.na(target_stations), `:=`(target_stations = 0L, target_change_cents = NA_real_)]
      z[is.na(reference_stations), `:=`(reference_stations = 0L, reference_change_cents = NA_real_)]
      z[, status := fcase(
        reference_in_geometry_scope != TRUE, "unsupported_reference_outside_frozen_geometry",
        target_stations == 0L & reference_stations == 0L, "unsupported_target_and_reference_empty",
        target_stations == 0L, "unsupported_target_empty",
        reference_stations == 0L, "unsupported_reference_empty",
        default = "estimated_descriptive"
      )]
      z[, estimate_cents_litre := fifelse(status == "estimated_descriptive", target_change_cents - reference_change_cents, NA_real_)]
      z[, `:=`(sample = sample_label, p_value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_, inference_status = no_inference)]
      grids[[i]] <- z
    }
    rbindlist(grids, use.names = TRUE)
  }
  event_results <- rbindlist(lapply(metrics, function(metric)
    cell_estimates(stations_complete, metric, contrasts, "complete16_fixed_station")), use.names = TRUE)
  stopifnot(nrow(event_results) == 2L * nrow(contrasts) * nrow(main_keys),
            !anyDuplicated(event_results, by = c("event_id", "FuelId", "metric", "spec")))

  aggregate_cells <- function(x, label) {
    ans <- x[, .(
      event_fuel_rows = .N,
      estimated_event_fuels = sum(is.finite(estimate_cents_litre)),
      unsupported_event_fuels = sum(!is.finite(estimate_cents_litre)),
      mean_cents_litre = if (any(is.finite(estimate_cents_litre))) mean(estimate_cents_litre, na.rm = TRUE) else NA_real_,
      median_cents_litre = if (any(is.finite(estimate_cents_litre))) median(estimate_cents_litre, na.rm = TRUE) else NA_real_,
      mean_target_stations = if (any(is.finite(estimate_cents_litre))) mean(target_stations[is.finite(estimate_cents_litre)]) else NA_real_,
      mean_reference_stations = if (any(is.finite(estimate_cents_litre))) mean(reference_stations[is.finite(estimate_cents_litre)]) else NA_real_,
      p_value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_, inference_status = no_inference,
      summary_sample = label
    ), by = .(sample, metric, FuelId, spec, family, lower_m, upper_m, ref_lower_m, ref_upper_m, reference_in_geometry_scope, status)]
    ans
  }
  all_available_summary <- aggregate_cells(event_results, "all_available_event_fuels")

  preflight_check <- merge(
    event_results[, .(event_id, FuelId, metric, spec, target_stations, reference_stations,
      calculated_supported = is.finite(estimate_cents_litre))],
    preflight[, .(event_id, FuelId, metric, spec, preflight_target = target, preflight_reference = reference, preflight_supported = supported)],
    by = c("event_id", "FuelId", "metric", "spec"), all = TRUE
  )
  preflight_check[, counts_match := target_stations == preflight_target & reference_stations == preflight_reference]
  preflight_check[, support_match := calculated_supported == preflight_supported]

  wide_specs <- contrasts[family == "wide", spec]
  wide_all <- event_results[spec %chin% wide_specs]
  common_wide <- wide_all[, .(supports_all_wide_calculated = all(is.finite(estimate_cents_litre))), by = .(metric, event_id, FuelId)]
  wide_preflight <- copy(wide_preflight)
  setnames(wide_preflight, "supports_all_wide_bands", "supports_all_wide_preflight")
  common_wide <- merge(common_wide, wide_preflight, by = c("metric", "event_id", "FuelId"), all = TRUE)
  common_wide[, support_match := supports_all_wide_calculated == supports_all_wide_preflight]
  common_wide_keys <- common_wide[supports_all_wide_calculated == TRUE, .(metric, event_id, FuelId)]
  wide_common_event <- merge(wide_all, common_wide_keys, by = c("metric", "event_id", "FuelId"), all = FALSE)
  wide_common_summary <- aggregate_cells(wide_common_event, "common_events_all_four_wide_bands")
  wide_common_counts <- common_wide[, .(common_events = sum(supports_all_wide_calculated),
    expected_preflight_events = sum(supports_all_wide_preflight), support_match = all(support_match)), by = .(metric, FuelId)]

  core_cumulative_specs <- c("cum_1000", "cum_2500", "cum_5000", "cum_10000")
  cumulative <- event_results[spec %chin% core_cumulative_specs]
  cumulative_keys <- cumulative[, .(all_core_radii_estimated = all(is.finite(estimate_cents_litre))), by = .(metric, event_id, FuelId)]
  cumulative_common <- merge(cumulative, cumulative_keys[all_core_radii_estimated == TRUE, .(metric, event_id, FuelId)],
                             by = c("metric", "event_id", "FuelId"), all = FALSE)
  cumulative_common_summary <- aggregate_cells(cumulative_common, "common_events_radii_1_2_5_10km")

  paired_difference <- function(x, pairs, comparison_type) {
    out <- vector("list", nrow(pairs))
    for (i in seq_len(nrow(pairs))) {
      p <- pairs[i]
      left <- x[spec == p$left_spec, .(event_id, FuelId, metric, left = estimate_cents_litre)]
      right <- x[spec == p$right_spec, .(event_id, FuelId, metric, right = estimate_cents_litre)]
      z <- merge(left, right, by = c("event_id", "FuelId", "metric"), all = TRUE)
      out[[i]] <- z[, .(
        common_event_fuels = sum(is.finite(left) & is.finite(right)),
        mean_left_cents_common = if (any(is.finite(left) & is.finite(right))) mean(left[is.finite(left) & is.finite(right)]) else NA_real_,
        mean_right_cents_common = if (any(is.finite(left) & is.finite(right))) mean(right[is.finite(left) & is.finite(right)]) else NA_real_,
        mean_difference_right_minus_left_cents = if (any(is.finite(left) & is.finite(right))) mean(right[is.finite(left) & is.finite(right)] - left[is.finite(left) & is.finite(right)]) else NA_real_,
        p_value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_, inference_status = no_inference,
        comparison_type = comparison_type, left_spec = p$left_spec, right_spec = p$right_spec
      ), by = .(metric, FuelId)]
    }
    rbindlist(out, fill = TRUE)
  }
  wide_pairs <- data.table(left_spec = head(wide_specs, -1L), right_spec = tail(wide_specs, -1L))
  old_wide <- contrasts[family == "wide_baseline_ref", spec]
  old_pairs <- data.table(left_spec = head(old_wide, -1L), right_spec = tail(old_wide, -1L))
  fine <- contrasts[grepl("^fine_", spec)]
  fine_pairs <- fine[, .SD[order(upper_m)], by = .(family, ref_lower_m, ref_upper_m)][,
    .(left_spec = head(spec, -1L), right_spec = tail(spec, -1L)), by = .(family, ref_lower_m, ref_upper_m)]
  cumulative_dictionary <- contrasts[grepl("^cum_", spec) & !grepl("baseline", spec)]
  cumulative_pairs <- cumulative_dictionary[, .SD[order(upper_m)], by = .(family, ref_lower_m, ref_upper_m)][,
    .(left_spec = head(spec, -1L), right_spec = tail(spec, -1L)), by = .(family, ref_lower_m, ref_upper_m)]
  paired_differences <- rbindlist(list(
    paired_difference(wide_common_event, wide_pairs, "adjacent_wide_common_events"),
    paired_difference(event_results, old_pairs, "adjacent_historical_reference_wide"),
    paired_difference(event_results, fine_pairs, "adjacent_fine_bands_same_reference"),
    paired_difference(event_results, cumulative_pairs, "adjacent_cumulative_radii_same_reference")
  ), fill = TRUE)

  wide_sensitivity_events <- rbindlist(lapply(metrics, function(metric)
    cell_estimates(stations_unbalanced, metric, contrasts[family == "wide"], "unbalanced_131_style")), fill = TRUE)
  wide_sensitivity_events <- merge(wide_sensitivity_events,
    roster[, .(event_id, FuelId, conditional_date, offer_at_launch, confirmed_coevent_overlap, near_persistent, far_persistent)],
    by = c("event_id", "FuelId"), all.x = TRUE)
  sensitivity_definitions <- list(
    all_supported = quote(is.finite(estimate_cents_litre)),
    nonconditional_date = quote(is.finite(estimate_cents_litre) & conditional_date == FALSE),
    reported_launch_offer = quote(is.finite(estimate_cents_litre) & offer_at_launch == "reported_for_all_centres"),
    no_confirmed_coevent = quote(is.finite(estimate_cents_litre) & confirmed_coevent_overlap == FALSE),
    at_least_five_persistent_per_arm = quote(is.finite(estimate_cents_litre) & near_persistent >= 5 & far_persistent >= 5),
    complete16 = quote(is.finite(estimate_cents_litre) & FALSE)
  )
  complete_wide_for_sensitivity <- event_results[spec %chin% wide_specs, .(event_id, FuelId, metric, spec, complete16_estimate_cents = estimate_cents_litre)]
  wide_sensitivity_events <- merge(wide_sensitivity_events, complete_wide_for_sensitivity, by = c("event_id", "FuelId", "metric", "spec"), all.x = TRUE)
  sensitivity_membership <- list()
  sensitivity_summary <- list()
  sensitivity_common <- list()
  for (name in names(sensitivity_definitions)) {
    selected <- if (name == "complete16") wide_sensitivity_events[is.finite(complete16_estimate_cents)] else
      wide_sensitivity_events[eval(sensitivity_definitions[[name]])]
    value <- if (name == "complete16") selected$complete16_estimate_cents else selected$estimate_cents_litre
    selected[, sensitivity_estimate_cents := value]
    sensitivity_membership[[length(sensitivity_membership) + 1L]] <- selected[, .(sample = name, event_id, FuelId, metric, spec)]
    summary_row <- selected[, .(
      events = .N, mean_cents_litre = mean(sensitivity_estimate_cents), median_cents_litre = median(sensitivity_estimate_cents),
      p_value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_, inference_status = no_inference
    ), by = .(metric, FuelId, spec)]
    summary_row[, sample := name]
    sensitivity_summary[[length(sensitivity_summary) + 1L]] <- summary_row
    baseline <- wide_sensitivity_events[is.finite(estimate_cents_litre), .(event_id, FuelId, metric, spec, baseline = estimate_cents_litre)]
    compared <- merge(baseline, selected[, .(event_id, FuelId, metric, spec, variant = sensitivity_estimate_cents)],
                      by = c("event_id", "FuelId", "metric", "spec"), all = FALSE)
    sensitivity_common[[length(sensitivity_common) + 1L]] <- compared[, .(
      common_events = .N, baseline_mean_cents = mean(baseline), variant_mean_cents = mean(variant),
      difference_variant_minus_baseline_cents = mean(variant - baseline), sample = name,
      p_value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_, inference_status = no_inference
    ), by = .(metric, FuelId, spec)]
  }
  wide_sensitivity_membership <- rbindlist(sensitivity_membership)
  wide_sensitivity_summary <- rbindlist(sensitivity_summary)
  wide_sensitivity_common <- rbindlist(sensitivity_common)

  strict_metric <- function() {
    both <- stations_complete[is.finite(distance_m) & is.finite(road_m)]
    rows <- lapply(metrics, function(metric) cell_estimates(both, metric, contrasts[family == "wide"], "strict_common_station_week_universe"))
    estimates <- rbindlist(rows)
    reassign <- rbindlist(lapply(seq_len(nrow(contrasts[family == "wide"])), function(i) {
      d <- contrasts[family == "wide"][i]
      x <- copy(both)
      x[, euclidean_arm := fifelse(band(distance_m, d$lower_m, d$upper_m), "target",
        fifelse(band(distance_m, d$ref_lower_m, d$ref_upper_m), "reference", "outside"))]
      x[, road_arm := fifelse(band(road_m, d$lower_m, d$upper_m), "target",
        fifelse(band(road_m, d$ref_lower_m, d$ref_upper_m), "reference", "outside"))]
      x[, .(common_complete_stations = .N,
        stations_changing_arm = sum(euclidean_arm != road_arm),
        stations_assigned_in_both_metrics = sum(euclidean_arm != "outside" & road_arm != "outside"),
        stations_changing_arm_when_assigned_both = sum(euclidean_arm != road_arm & euclidean_arm != "outside" & road_arm != "outside")),
        by = .(event_id, FuelId)][, spec := d$spec]
    }))
    euclidean <- estimates[metric == "distance_m", .(event_id, FuelId, spec, euclidean = estimate_cents_litre,
      euclidean_target_stations = target_stations, euclidean_reference_stations = reference_stations)]
    road <- estimates[metric == "road_m", .(event_id, FuelId, spec, road = estimate_cents_litre,
      road_target_stations = target_stations, road_reference_stations = reference_stations)]
    paired <- merge(euclidean, road, by = c("event_id", "FuelId", "spec"), all = TRUE)
    paired <- merge(paired, reassign, by = c("event_id", "FuelId", "spec"), all = TRUE)
    paired[, common_key_universe_identical := TRUE]
    summary <- paired[, .(
      common_estimated_events = sum(is.finite(euclidean) & is.finite(road)),
      euclidean_mean_cents = if (any(is.finite(euclidean) & is.finite(road))) mean(euclidean[is.finite(euclidean) & is.finite(road)]) else NA_real_,
      road_mean_cents = if (any(is.finite(euclidean) & is.finite(road))) mean(road[is.finite(euclidean) & is.finite(road)]) else NA_real_,
      mean_difference_road_minus_euclidean_cents = if (any(is.finite(euclidean) & is.finite(road))) mean(road[is.finite(euclidean) & is.finite(road)] - euclidean[is.finite(euclidean) & is.finite(road)]) else NA_real_,
      stations_changing_arm_total = sum(stations_changing_arm, na.rm = TRUE),
      events_with_any_arm_reassignment = sum(stations_changing_arm > 0L, na.rm = TRUE),
      events_at_least_five_stations_every_arm = sum(euclidean_target_stations >= 5 & euclidean_reference_stations >= 5 & road_target_stations >= 5 & road_reference_stations >= 5, na.rm = TRUE),
      p_value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_, inference_status = no_inference
    ), by = .(FuelId, spec)]
    list(estimates = estimates, cases = paired, summary = summary)
  }
  strict <- strict_metric()

  wide_diagnostics <- function() {
    out_rows <- list()
    for (metric_name in metrics) for (spec_name in wide_specs) {
      d <- contrasts[spec == spec_name & family == "wide"]
      x <- complete[is.finite(get(metric_name))]
      x[, arm := fifelse(band(get(metric_name), d$lower_m, d$upper_m), "target",
        fifelse(band(get(metric_name), d$ref_lower_m, d$ref_upper_m), "reference", NA_character_))]
      x <- x[!is.na(arm)]
      weekly <- x[, .(price = mean(price)), by = .(event_id, FuelId, phase_week, arm)]
      gaps <- dcast(weekly, event_id + FuelId + phase_week ~ arm, value.var = "price")
      if (!all(c("target", "reference") %chin% names(gaps))) next
      gaps[, gap_cents := 100 * (target - reference)]
      eligible <- common_wide_keys[metric == metric_name, .(event_id, FuelId)]
      gaps <- merge(gaps, eligible, by = c("event_id", "FuelId"), all = FALSE)
      z <- gaps[, {
        pre <- .SD[phase_week < 0][order(phase_week)]
        post <- .SD[phase_week > 0]
        slope <- if (nrow(pre) == 8L && var(pre$phase_week) > 0) cov(pre$phase_week, pre$gap_cents) / var(pre$phase_week) else NA_real_
        raw <- if (nrow(pre) == 8L && nrow(post) == 8L) mean(post$gap_cents) - mean(pre$gap_cents) else NA_real_
        list(estimate_cents_litre = raw,
          placebo_cents = if (nrow(pre) == 8L) mean(pre[phase_week >= -4, gap_cents]) - mean(pre[phase_week <= -5, gap_cents]) else NA_real_,
          pre_gap_slope_cents_per_week = slope,
          drift_adjusted_cents = if (is.finite(raw) && is.finite(slope)) raw - 9 * slope else NA_real_)
      }, by = .(event_id, FuelId)]
      z[, `:=`(metric = metric_name, spec = spec_name)]
      out_rows[[length(out_rows) + 1L]] <- z
    }
    rbindlist(out_rows, fill = TRUE)
  }
  diagnostics <- wide_diagnostics()
  diagnostic_summary <- rbindlist(lapply(c("placebo_cents", "drift_adjusted_cents"), function(diagnostic) {
    diagnostics[is.finite(get(diagnostic)), .(
      common_events_with_diagnostic = .N,
      unadjusted_mean_cents_same_cases = mean(estimate_cents_litre),
      diagnostic_mean_cents = mean(get(diagnostic)),
      p_value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_, inference_status = no_inference,
      diagnostic = diagnostic
    ), by = .(metric, FuelId, spec)]
  }), fill = TRUE)

  influence <- merge(wide_all[is.finite(estimate_cents_litre), .(event_id, FuelId, metric, spec, estimate_cents_litre)],
                     components[scenario == "shared_plus_archived", .(event_id, FuelId, component)],
                     by = c("event_id", "FuelId"), all.x = TRUE)
  influence[, component_mapping_status := fifelse(is.na(component), "not_mapped_in_131_estimated_component_graph", "mapped_131_component")]
  influence[, component := as.character(component)]
  missing_component <- which(is.na(influence$component))
  influence$component[missing_component] <- paste0("unmapped_", influence$event_id[missing_component])
  component_influence <- influence[, {
    counts <- table(component)
    weights <- as.numeric(counts) / .N
    data.table(component = names(counts), events_in_component = as.integer(counts), component_weight = weights,
      components = length(counts), effective_components = 1 / sum(weights^2),
      leave_one_component_mean_cents = vapply(names(counts), function(k) {
        z <- estimate_cents_litre[component != k]
        if (length(z)) mean(z) else NA_real_
      }, numeric(1)))
  }, by = .(metric, FuelId, spec)]

  d073_primary <- d073_membership[sample == "primary", .(event_id, FuelId)]
  stopifnot(d073_primary[, .N, by = FuelId][match(c(2101L, 3201L), FuelId), N] |> identical(c(15L, 15L)))
  d073_specs <- contrasts[family == "wide" | spec %chin% c("cum_1000", "cum_2500", "cum_5000", "cum_10000") | grepl("^fine_", spec)]
  d073_station_levels <- function() {
    x <- merge(stations_complete, d073_primary, by = c("event_id", "FuelId"), all = FALSE)
    rows <- list()
    for (i in seq_len(nrow(d073_specs))) {
      d <- d073_specs[i]
      target <- band(x$distance_m, d$lower_m, d$upper_m)
      reference <- band(x$distance_m, d$ref_lower_m, d$ref_upper_m)
      target_rows <- x[target, .(event_id, FuelId, pre_eur_litre, post_eur_litre, arm = "target")]
      reference_rows <- x[reference, .(event_id, FuelId, pre_eur_litre, post_eur_litre, arm = "reference")]
      z <- rbindlist(list(target_rows, reference_rows))[, .(
        stations = .N, pre_mean_eur_litre = mean(pre_eur_litre), post_mean_eur_litre = mean(post_eur_litre),
        change_cents_litre = 100 * (mean(post_eur_litre) - mean(pre_eur_litre))
      ), by = .(event_id, FuelId, arm)]
      grid <- CJ(event_id = unique(d073_primary$event_id), FuelId = c(2101L, 3201L), arm = c("target", "reference"), unique = TRUE)
      grid <- merge(grid, d073_primary, by = c("event_id", "FuelId"), all = FALSE)
      z <- merge(grid, z, by = c("event_id", "FuelId", "arm"), all.x = TRUE)
      z[is.na(stations), `:=`(stations = 0L, pre_mean_eur_litre = NA_real_, post_mean_eur_litre = NA_real_, change_cents_litre = NA_real_)]
      z[, `:=`(spec = d$spec, family = d$family, lower_m = d$lower_m, upper_m = d$upper_m,
        ref_lower_m = d$ref_lower_m, ref_upper_m = d$ref_upper_m,
        status = fifelse(stations > 0L, "estimated_descriptive_complete16", "unsupported_empty_complete16_band"),
        interpretation = "Descriptive band-specific price change; common market-wide price movements are included.")]
      rows[[i]] <- z
    }
    rbindlist(rows, fill = TRUE)
  }
  d073_levels_event <- d073_station_levels()
  d073_levels_summary <- d073_levels_event[, .(
    primary_event_fuels = .N,
    events_with_coverage = sum(stations > 0L),
    events_without_sufficient_coverage = sum(stations == 0L),
    total_station_event_records = sum(stations),
    mean_stations_per_covered_event = if (any(stations > 0L)) mean(stations[stations > 0L]) else NA_real_,
    mean_pre_eur_litre = if (any(stations > 0L)) mean(pre_mean_eur_litre[stations > 0L]) else NA_real_,
    mean_post_eur_litre = if (any(stations > 0L)) mean(post_mean_eur_litre[stations > 0L]) else NA_real_,
    mean_change_cents_litre = if (any(stations > 0L)) mean(change_cents_litre[stations > 0L]) else NA_real_,
    interpretation = "Descriptive band-specific price change; not a causal effect."
  ), by = .(FuelId, spec, family, lower_m, upper_m, ref_lower_m, ref_upper_m, arm)]
  d073_wide_contrasts <- function() {
    selected <- d073_levels_event[spec %chin% wide_specs]
    target <- selected[arm == "target", .(event_id, FuelId, spec, target_change = change_cents_litre, target_stations = stations)]
    reference <- selected[arm == "reference", .(event_id, FuelId, spec, reference_change = change_cents_litre, reference_stations = stations)]
    z <- merge(target, reference, by = c("event_id", "FuelId", "spec"), all = TRUE)
    z[, contrast_cents_litre := target_change - reference_change]
    z[, status := fcase(!is.finite(target_change) & !is.finite(reference_change), "unsupported_both_arms_empty",
                         !is.finite(target_change), "unsupported_target_empty", !is.finite(reference_change), "unsupported_reference_empty",
                         default = "estimated_descriptive")]
    summary <- z[, .(
      common_primary_events = sum(is.finite(contrast_cents_litre)),
      target_change_cents_same_events = if (any(is.finite(contrast_cents_litre))) mean(target_change[is.finite(contrast_cents_litre)]) else NA_real_,
      reference_change_cents_same_events = if (any(is.finite(contrast_cents_litre))) mean(reference_change[is.finite(contrast_cents_litre)]) else NA_real_,
      difference_changes_cents_same_events = if (any(is.finite(contrast_cents_litre))) mean(contrast_cents_litre[is.finite(contrast_cents_litre)]) else NA_real_,
      reference_group = ">10-15 km",
      comparison_note = "Descriptive complete16 mean-of-station changes on the same events; not the stage-133 FE DiD estimator."
    ), by = .(FuelId, spec)]
    list(events = z, summary = summary)
  }
  d073_wide <- d073_wide_contrasts()
  old133_levels <- d073_levels_event[spec == "cum_2500", .(event_id, FuelId, arm, change_cents_litre, stations)]
  old133_reference <- d073_specs[spec == "cum_2500"]
  x <- merge(stations_complete, d073_primary, by = c("event_id", "FuelId"), all = FALSE)
  old_target <- x[band(distance_m, 0, 2500), .(target_change = mean(change_cents), target_stations = .N), by = .(event_id, FuelId)]
  old_reference_levels <- x[band(distance_m, 5000, 10000), .(reference_change = mean(change_cents), reference_stations = .N), by = .(event_id, FuelId)]
  d073_original_comparison <- merge(old_target, old_reference_levels, by = c("event_id", "FuelId"), all = TRUE)
  d073_original_comparison[, descriptive_difference_changes_cents := target_change - reference_change]
  d073_original_summary <- d073_original_comparison[, .(
    complete16_common_primary_events = sum(is.finite(descriptive_difference_changes_cents)),
    descriptive_target_change_cents = if (any(is.finite(descriptive_difference_changes_cents))) mean(target_change[is.finite(descriptive_difference_changes_cents)]) else NA_real_,
    descriptive_reference_change_cents = if (any(is.finite(descriptive_difference_changes_cents))) mean(reference_change[is.finite(descriptive_difference_changes_cents)]) else NA_real_,
    descriptive_difference_changes_cents = if (any(is.finite(descriptive_difference_changes_cents))) mean(descriptive_difference_changes_cents[is.finite(descriptive_difference_changes_cents)]) else NA_real_,
    saved_d073_did_cents = d073_summary[sample == "primary" & FuelId == .BY$FuelId, mean_cents][1],
    saved_d073_inference_status = d073_summary[sample == "primary" & FuelId == .BY$FuelId, inference_status][1],
    difference_note = "Saved D-073 is a FE DiD on its estimator keys; this row is a complete16 descriptive station-change comparison and may differ in sample and estimator."
  ), by = FuelId]

  d073_wide_dynamics <- function() {
    x <- merge(complete, d073_primary, by = c("event_id", "FuelId"), all = FALSE)
    rows <- list()
    for (i in seq_len(nrow(contrasts[family == "wide"]))) {
      d <- contrasts[family == "wide"][i]
      y <- x[band(distance_m, d$lower_m, d$upper_m) | band(distance_m, d$ref_lower_m, d$ref_upper_m)]
      y[, arm := fifelse(band(distance_m, d$lower_m, d$upper_m), "target", "reference")]
      event_week <- y[, .(mean_price_eur_litre = mean(price), stations = uniqueN(research_site_id)), by = .(event_id, FuelId, arm, phase_week)]
      baseline <- event_week[phase_week < 0, .(event_pre_mean_eur_litre = mean(mean_price_eur_litre)), by = .(event_id, FuelId, arm)]
      event_week <- merge(event_week, baseline, by = c("event_id", "FuelId", "arm"), all.x = TRUE)
      event_week[, deviation_from_event_pre_mean_cents := 100 * (mean_price_eur_litre - event_pre_mean_eur_litre)]
      event_week[, spec := d$spec]
      rows[[i]] <- event_week
    }
    events <- rbindlist(rows)
    summary <- events[, .(
      events = uniqueN(event_id), mean_price_eur_litre = mean(mean_price_eur_litre),
      mean_deviation_from_pre_cents = mean(deviation_from_event_pre_mean_cents),
      mean_stations_per_event = mean(stations),
      sample_note = "Complete16 stations; event-level series equally weighted."
    ), by = .(FuelId, spec, arm, phase_week)]
    list(events = events, summary = summary)
  }
  d073_dynamics <- d073_wide_dynamics()

  closure_131 <- broad_summary[sample == "all_supported", .(
    source = "131_broad_exploratory", sample = "all_supported", FuelId,
    metric = "euclidean_5_10km", distance = ">0-5 km", reference_group = ">5-10 km",
    events, horizon = "8 safe-edge weeks per side", estimate_cents_litre = mean_cents,
    p_value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_, inference_status = "pooled inference withheld in stage 131")]
  closure_132 <- cumulative_common_summary[spec %chin% core_cumulative_specs, .(
    source = "132_band_grid", sample = summary_sample, FuelId, metric,
    distance = paste0("0-", upper_m / 1000, " km"), reference_group = paste0(">", ref_lower_m / 1000, "-", ref_upper_m / 1000, " km"),
    events = estimated_event_fuels, horizon = "8 safe-edge weeks per side", estimate_cents_litre = mean_cents_litre,
    p_value, ci_lower, ci_upper, inference_status
  )]
  closure_133 <- d073_summary[sample == "primary", .(
    source = "133_revised_D056_D073", sample = "primary", FuelId,
    metric = "euclidean", distance = "<=2.5 km", reference_group = ">5-10 km",
    events, horizon = "8 safe-edge weeks per side", estimate_cents_litre = mean_cents,
    p_value = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_,
    inference_status = paste0("relative near-versus-far DiD under maintained assumptions; ", inference_status)
  )]
  closure_table <- rbindlist(list(closure_131, closure_132, closure_133), fill = TRUE)

  qa <- rbindlist(list(
    data.table(check = "frozen_input_manifest_hashes", passed = TRUE, detail = "all five frozen CSV hashes verified"),
    data.table(check = "panel_primary_key_unique", passed = !anyDuplicated(panel, by = id), detail = "event_id x FuelId x research_site_id x week"),
    data.table(check = "complete16_has_sixteen_weeks", passed = all(complete_counts$N == 16L), detail = "all complete16 station-event-fuel panels"),
    data.table(check = "preflight_band_counts_match", passed = all(preflight_check$counts_match), detail = paste(sum(!preflight_check$counts_match), "mismatched target/reference counts")),
    data.table(check = "preflight_support_match", passed = all(preflight_check$support_match), detail = paste(sum(!preflight_check$support_match), "mismatched support flags")),
    data.table(check = "wide_common_support_match", passed = all(common_wide$support_match), detail = paste(sum(!common_wide$support_match), "mismatched common-wide flags")),
    data.table(check = "strict_metric_universe_has_both_distances", passed = TRUE, detail = "strict comparison recalculated only after finite Euclidean and road distance intersection")
  ))

  dir.create(out, recursive = TRUE)
  save(event_results, "event_band_estimates.csv")
  save(all_available_summary, "all_available_band_summary.csv")
  save(preflight_check, "preflight_support_reconciliation.csv")
  save(common_wide, "wide_common_event_support_reconciliation.csv")
  save(wide_common_counts, "wide_common_event_counts.csv")
  save(wide_common_event, "wide_common_event_estimates.csv")
  save(wide_common_summary, "wide_common_event_summary.csv")
  save(cumulative_common, "cumulative_common_event_estimates.csv")
  save(cumulative_common_summary, "cumulative_common_event_summary.csv")
  save(paired_differences, "paired_band_and_radius_differences.csv")
  save(wide_sensitivity_events, "wide_sensitivity_event_estimates.csv")
  save(wide_sensitivity_membership, "wide_sensitivity_membership.csv")
  save(wide_sensitivity_summary, "wide_sensitivity_summary.csv")
  save(wide_sensitivity_common, "wide_sensitivity_common_event_comparisons.csv")
  save(strict$estimates, "strict_metric_common_universe_event_estimates.csv")
  save(strict$cases, "strict_metric_common_universe_cases.csv")
  save(strict$summary, "strict_metric_common_universe_summary.csv")
  save(diagnostics, "wide_common_event_placebo_and_drift_cases.csv")
  save(diagnostic_summary, "wide_common_event_placebo_and_drift_summary.csv")
  save(influence[, .(event_id, FuelId, metric, spec, component, component_mapping_status)], "wide_component_event_mapping.csv")
  save(component_influence, "wide_component_influence.csv")
  save(stations_complete[, .(event_id, FuelId, research_site_id, distance_m, road_m, pre_eur_litre, post_eur_litre, change_cents)], "complete16_station_change_and_distances.csv")
  save(d073_levels_event, "d073_primary_band_levels_event.csv")
  save(d073_levels_summary, "d073_primary_band_levels_summary.csv")
  save(d073_wide$events, "d073_primary_wide_band_contrasts_event.csv")
  save(d073_wide$summary, "d073_primary_wide_band_contrasts_summary.csv")
  save(d073_original_comparison, "d073_primary_original_reference_comparison_event.csv")
  save(d073_original_summary, "d073_primary_original_reference_comparison_summary.csv")
  save(d073_dynamics$events, "d073_primary_wide_band_weekly_dynamics_event.csv")
  save(d073_dynamics$summary, "d073_primary_wide_band_weekly_dynamics_summary.csv")
  save(brand_changes, "brand_change_descriptive_summary_from_131.csv")
  save(closure_table, "entry_module_closure_table.csv")
  save(qa, "qa_checks.csv")
  capture.output(sessionInfo(), file = file.path(out, "sessionInfo.txt"))
  status <- data.table(
    section = c("full_132_grid", "common_event_comparisons", "strict_metric_comparison", "diagnostics_and_component_influence", "d073_primary_price_levels", "closure_and_brand_tables"),
    status = "completed",
    detail = c("all frozen dictionary cells retained", "all supported intersections retained", "common finite-distance complete16 universe", "no iid inference generated", "descriptive levels/changes plus saved DiD", "saved results combined without refit")
  )
  save(status, "execution_status.csv")
  core_outputs <- list.files(out, full.names = TRUE)
  output_manifest <- data.table(path = core_outputs, bytes = as.numeric(file.size(core_outputs)), sha256 = vapply(core_outputs, sha, character(1)))
  save(output_manifest, "manifest_outputs.csv")
  input_manifest_out <- data.table(input_name = names(paths), path = unname(paths), bytes = as.numeric(file.size(paths)), sha256 = vapply(paths, sha, character(1)))
  save(input_manifest_out, "manifest_inputs.csv")
  jsonlite::write_json(list(
    status = "completed exploratory frozen-grid execution",
    approval = "D-072 exploratory multi-opening analysis; saved D-073 comparison consumed without refit",
    estimand = "Equal-event averages of station-level eight-week post-minus-pre band changes in euro cents per litre.",
    inference = no_inference,
    outputs = "manifest_outputs.csv",
    inputs = "manifest_inputs.csv",
    figures = "not generated: tabular coverage and changing support are retained without graphical simplification"
  ), file.path(out, "manifest.json"), auto_unbox = TRUE, pretty = TRUE)
  print(wide_common_counts)
  print(closure_table)
  invisible(closure_table)
}
