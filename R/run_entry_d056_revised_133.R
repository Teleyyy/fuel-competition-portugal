run_entry_d056_revised_133 <- function(out = "outputs/entry_d056_revised_133") {
  if (file.exists(out)) stop("Choose a new output directory.")
  for (pkg in c("data.table", "fixest", "digest", "jsonlite")) {
    if (!requireNamespace(pkg, quietly = TRUE)) stop("Missing package: ", pkg)
  }
  csv <- function(x) data.table::fread(x, colClasses = c(event_id = "character"))
  bind <- data.table::rbindlist
  sha <- function(x) {
    con <- file(x, "rb")
    on.exit(close(con))
    digest::digest(readBin(con, "raw", n = file.size(x)), algo = "sha256", serialize = FALSE)
  }
  input <- "outputs/entry_broad_131_inputs"
  result <- "outputs/entry_broad_131_results"
  stage129 <- "outputs/entry_module_close_129"
  follow <- "outputs/entry_study_128_followup"
  ims <- file.path(input, "manifest.json")
  rms <- file.path(result, "manifest.json")
  fms <- file.path(follow, "release_manifest.json")
  out129 <- file.path(stage129, "manifest_outputs.csv")
  im <- jsonlite::fromJSON(ims)
  rm <- jsonlite::fromJSON(rms)
  fm <- jsonlite::fromJSON(fms)
  stopifnot(sha(ims) == rm$input_manifest_sha256)
  panel_file <- file.path(input, "eight_week_panel.csv")
  stopifnot(sha(panel_file) == im$outputs[["eight_week_panel.csv"]])
  verified_csv <- function(path, hash) {
    stopifnot(sha(path) == hash)
    csv(path)
  }
  efile <- file.path(result, "event_estimates_and_exclusions.csv")
  kfile <- file.path(result, "estimator_keys.csv")
  cfile <- file.path(result, "dependency_components.csv")
  sfile <- file.path(stage129, "01_d056_feasibility.csv")
  cofile <- file.path(follow, "coevents/opening_coevent_screen.csv")
  afile <- file.path(follow, "comparisons/opening_full_matrix.csv")
  e <- verified_csv(efile, rm$outputs[["event_estimates_and_exclusions.csv"]])
  keys <- verified_csv(kfile, rm$outputs[["estimator_keys.csv"]])
  comp <- verified_csv(cfile, rm$outputs[["dependency_components.csv"]])
  s <- verified_csv(sfile, data.table::fread(out129)[path == sfile]$sha256)
  archive <- verified_csv(afile, fm$outputs[[afile]])
  stopifnot(sha(cofile) == fm$outputs[[cofile]])
  co <- data.table::fread(cofile, colClasses = c(station_id = "character"))
  possible <- unique(co[inclusive_overlap_candidate == TRUE, station_id])
  keep <- c("event_id", "FuelId", "physical_novelty_pass", "geometry_pass", "interval_pass",
            "coevent_pass", "calendar_window_pass", "nonconditional_bounds_pass", "frielas_scenario_pass")
  ledger <- merge(e[FuelId %in% c(2101, 3201)], s[, ..keep],
                  by = c("event_id", "FuelId"), all.x = TRUE)
  date_roles <- c("reported_first_sale_day", "reported_opening_day", "reported_launch_day",
                  "announced_opening_day", "announced_and_same_day_dgeg", "reported_first_week",
                  "reported_opening_month", "network_bounded_interval", "network_interval_parcel_resolved",
                  "explicit_future_then_dgeg")
  ledger[, eligible_before_support := role_131 == "main" & physical_novelty_pass &
    geometry_pass & interval_pass & coevent_pass & calendar_window_pass & nonconditional_bounds_pass &
    frielas_scenario_pass & date_role %in% date_roles]
  stopifnot(!anyNA(ledger$eligible_before_support), !anyDuplicated(ledger, by = c("event_id", "FuelId")))
  ledger[, admitted := eligible_before_support & near_pre >= 2 & far_pre >= 2]
  ledger[, usable := admitted & fit_status == "estimated"]
  ledger[, inclusive_coevent_candidate := event_id %in% possible]
  ledger[, release_status := data.table::fifelse(usable, "retained",
    data.table::fifelse(admitted, "insufficient_realised_support",
      data.table::fifelse(eligible_before_support, "insufficient_prequalified_stations", "evidence_or_coevent_gate")))]
  selected <- ledger[eligible_before_support == TRUE & fit_status == "estimated"]
  id <- c("event_id", "FuelId", "research_site_id", "week", "near", "post")
  k <- merge(keys, selected[, .(event_id, FuelId)], by = c("event_id", "FuelId"))
  panel <- merge(csv(panel_file), k, by = id)
  stopifnot(nrow(panel) == nrow(k), !anyDuplicated(panel, by = id))
  coef_fit <- function(d, variable, outcome = "price") {
    f <- as.formula(paste(outcome, "~", variable, "| research_site_id + week"))
    fit <- fixest::feols(f, data = d, fixef.rm = "none", vcov = "iid", nthreads = 2, notes = FALSE)
    value <- unname(coef(fit)[variable])
    stopifnot(nobs(fit) == nrow(d), length(value) == 1L, is.finite(value))
    value
  }
  diagnostic <- function(d) {
    evaluated <- function(expr) tryCatch(expr, error = function(e) NA_real_)
    d[, near_post := near * post]
    d[, near_elapsed := near * (as.numeric(as.Date(week)) - min(as.numeric(as.Date(week)))) / 7]
    baseline <- coef_fit(d, "near_post")
    pre <- d[post == 0]
    pre[, placebo := near * as.integer(phase_week >= -4)]
    placebo <- evaluated(coef_fit(pre, "placebo"))
    slope <- evaluated(coef_fit(pre, "near_elapsed"))
    adjusted <- NA_real_
    if (is.finite(slope)) {
      d[, adjusted_price := price - slope * near_elapsed]
      adjusted <- evaluated(coef_fit(d, "near_post", "adjusted_price"))
    }
    list(refit_cents = 100 * baseline, placebo_cents = 100 * placebo,
         pre_gap_slope_cents_per_week = 100 * slope, drift_adjusted_cents = 100 * adjusted)
  }
  di <- panel[, diagnostic(data.table::copy(.SD)), by = .(event_id, FuelId)]
  stopifnot(!anyDuplicated(di, by = c("event_id", "FuelId")))
  selected <- merge(selected, di, by = c("event_id", "FuelId"))
  stopifnot(nrow(selected) == nrow(di), all(abs(selected$refit_cents - selected$contrast_cents) < 1e-8))
  primary <- selected[usable == TRUE]
  cohorts <- list(primary = primary,
    require_same_product_reporting = primary[offer_at_launch == "reported_for_all_centres"],
    exact_calendar_day = primary[event_lower == event_upper],
    at_least_one_pre_site_per_arm = selected[near_pre >= 1 & far_pre >= 1],
    at_least_five_pre_sites_per_arm = primary[near_pre >= 5 & far_pre >= 5],
    exclude_inclusive_coevent_leads = primary[inclusive_coevent_candidate == FALSE])
  membership <- bind(lapply(names(cohorts), function(name)
    cohorts[[name]][, .(sample = name, event_id, FuelId)]))
  tab <- bind(lapply(names(cohorts), function(name) bind(lapply(c(2101, 3201), function(fuel) {
    z <- cohorts[[name]][FuelId == fuel]
    n <- nrow(z)
    data.table::data.table(sample = name, FuelId = fuel, events = n,
      mean_cents = if (n) mean(z$refit_cents) else NA_real_,
      median_cents = if (n) median(z$refit_cents) else NA_real_, p_value = NA_real_,
      inference_status = "pooled p-value withheld: no justified reference distribution")
  }))))
  diag_summary <- bind(lapply(c("placebo_cents", "drift_adjusted_cents"), function(name) {
    primary[is.finite(get(name)), .(events = .N, unadjusted_same_cases = mean(refit_cents),
                                   diagnostic_cents = mean(get(name))), by = FuelId][, diagnostic := name]
  }))
  influence <- merge(primary[, .(event_id, FuelId, refit_cents)],
    comp[scenario == "shared_plus_archived", .(event_id, FuelId, component)],
    by = c("event_id", "FuelId"), all.x = TRUE)
  stopifnot(nrow(influence) == nrow(primary), !anyNA(influence$component))
  concentration <- influence[, {
    count <- table(component)
    weight <- as.numeric(count)/.N
    loo <- vapply(names(count), function(c) {
      x <- refit_cents[component != c]
      if (length(x)) mean(x) else NA_real_
    }, numeric(1))
    .(component = names(count), events_in_component = as.integer(count), weight = weight,
      components = length(count), effective_components = 1 / sum(weight^2), leave_one_component_mean_cents = loo)
  }, by = FuelId]
  reference <- merge(primary[, .(event_id, FuelId)], archive[metric == "euclidean" & horizon == 8 &
    design %in% c("base", "outer_reference") & is.finite(estimate_cents_litre)], by = c("event_id", "FuelId"))
  reference <- data.table::dcast(reference, event_id + FuelId ~ design, value.var = "estimate_cents_litre")
  reference <- reference[is.finite(base) & is.finite(outer_reference)]
  ref_summary <- reference[, .(events = .N, mean_5_10km = mean(base), mean_10_15km = mean(outer_reference)),
                           by = FuelId]
  dir.create(out, recursive = TRUE)
  save <- function(x, name) data.table::fwrite(x, file.path(out, name))
  save(ledger, "admission_ledger.csv")
  save(selected, "event_estimates_and_diagnostics.csv")
  save(membership, "sensitivity_membership.csv")
  save(tab, "equal_event_summary.csv")
  save(diag_summary, "placebo_and_drift_summary.csv")
  save(concentration, "component_influence.csv")
  save(reference, "common_event_reference_cases.csv")
  save(ref_summary, "common_event_reference_summary.csv")
  save(merge(k, primary[, .(event_id, FuelId)], by = c("event_id", "FuelId")), "primary_estimator_keys.csv")
  capture.output(sessionInfo(), file = file.path(out, "sessionInfo.txt"))
  hash_all <- function(x) as.list(setNames(vapply(x, sha, character(1)), x))
  jsonlite::write_json(list(status = "executed revised D-056 comparison; causal interpretation conditional",
    inputs = hash_all(c(ims, rms, fms, out129, panel_file, efile, kfile, cfile, sfile, cofile, afile,
                        "analysis/ENTRY_D056_REVISED_133.md", "R/run_entry_d056_revised_133.R")),
    outputs = hash_all(list.files(out, full.names = TRUE))), file.path(out, "manifest.json"),
    pretty = TRUE, auto_unbox = TRUE)
  print(tab)
  print(diag_summary)
  print(ref_summary)
  invisible(tab)
}
