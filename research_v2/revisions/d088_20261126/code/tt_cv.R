# D-085/D-086 C3: out-of-sample race; rival block in minutes (P1) vs the same block in OSRM P1 km (main contrast, D-086);
# the existing D-076 km block is kept as a gated control.
# Same folds and scoring masks as spatial_prediction_v2/v3_blocks; full models (R+P+A+T+K) for the type and brand sets;
# baselines municipality x year (MAIN) and district x year (MAIN_SUBSET and DIST_FULL).
# Gate: the km version must reproduce v3_blocks / v3_blocks_district fold SSE for the same subsets (rel. 1e-9).
# Run from repo root: Rscript research_v2/code/tt_cv.R
suppressPackageStartupMessages({library(data.table); library(fixest)})
V <- "research_v2"; TT <- file.path(V, "results/travel_time_v1"); OUT <- file.path(TT, "estimates"); dir.create(OUT, showWarnings = FALSE)
FINE <- c(1, 2, 3, 4, 5, 6, 7.5, 10, 12.5, 15, 20)
kmt <- fread(file.path(TT, "matched_km_thresholds.csv"))
kstar <- kmt[kmt$grid == "fine"][order(t)][, which.min(abs(km - 2.5))]
counts <- as.data.table(arrow::read_parquet(file.path(TT, "rival_counts_tt.parquet"))); counts[, fuel_id := as.character(fuel_id)]
folds <- fread(file.path(V, "results/spatial_prediction_v2/spatial_site_folds.csv"))
lk <- fread(file.path(V, "data/municipality_district_lookup.csv"), encoding = "UTF-8")
pop <- paste0("pop_ring_", c("0_1", "1_2_5", "2_5_5", "5_10", "10_20", "20_40"), "km")
P <- paste0("l_", pop); A <- c("a_junction", "ctrl_on_carriageway", "ctrl_via_junction"); Tr <- c("l_traffic_max_lv_adt_250m", "l_traffic_mean_lv_adt_2500m")
wide <- function(met, tag) {
  w <- counts[counts$metric == met]
  z <- dcast(w, research_site_id + year + fuel_id ~ band, value.var = c("n_other", "n_same", "n_unknown", "cum_other", "cum_same", "cum_unknown"))
  setnames(z, setdiff(names(z), c("research_site_id", "year", "fuel_id")), paste0(tag, setdiff(names(z), c("research_site_id", "year", "fuel_id")))); z
}
rival_blocks <- list(
  km_circle = paste0(c("cum_other_", "cum_same_", "cum_unknown_"), 5),
  km_bands = unlist(lapply(c("n_other_", "n_same_", "n_unknown_"), function(p) paste0(p, 1:20))),
  osrmkm_circle = paste0(c("o_cum_other_", "o_cum_same_", "o_cum_unknown_"), 5),
  osrmkm_bands = unlist(lapply(c("o_n_other_", "o_n_same_", "o_n_unknown_"), function(p) paste0(p, 1:20))),
  min_circle = paste0(c("f_cum_other_", "f_cum_same_", "f_cum_unknown_"), kstar),
  min_fine_bands = unlist(lapply(c("f_n_other_", "f_n_same_", "f_n_unknown_"), function(p) paste0(p, 1:11))),
  min_coarse_bands = unlist(lapply(c("c_n_other_", "c_n_same_", "c_n_unknown_"), function(p) paste0(p, 1:7))))
scores <- list()
for (fuel in c("2101", "3201")) {
  x <- as.data.table(arrow::read_parquet(file.path(V, "data/model_frames", paste0(fuel, "_directed_road.parquet"))))
  x[, fuel_id := as.character(fuel_id)]
  for (n in c(pop, "traffic_max_lv_adt_250m", "traffic_mean_lv_adt_2500m")) x[, (paste0("l_", n)) := log1p(get(n))]
  x <- merge(x, wide("min_fine_P1", "f_"), by = c("research_site_id", "year", "fuel_id"))
  x <- merge(x, wide("min_coarse_P1", "c_"), by = c("research_site_id", "year", "fuel_id"))
  x <- merge(x, wide("osrmkm_d076", "o_"), by = c("research_site_id", "year", "fuel_id"))
  x <- merge(x, folds[, .(research_site_id, fold)], by = "research_site_id"); x <- merge(x, lk, by = "municipality")
  x[, key := paste(research_site_id, year, fuel_id, sep = "|")]
  for (f in 1:10) {
    tr <- x[fold != f]; cand <- x[fold == f]
    sup <- cand$brand_record_year %chin% tr$brand_record_year & cand$type_l1_record_year %chin% tr$type_l1_record_year
    main <- cand[sup & paste(municipality, year) %chin% paste(tr$municipality, tr$year)]
    dfull <- cand[sup & paste(district, year) %chin% paste(tr$district, tr$year)]
    for (geo in c("municipality", "district")) for (set in c("TYPE", "BRAND")) for (rb in names(rival_blocks)) {
      K <- if (set == "TYPE") "i(type_l1_record_year, ref = 'oil_major')" else NULL
      fe <- paste0(geo, "^year", if (set == "BRAND") " + brand_record_year" else "")
      fm <- as.formula(paste("relative_price_cents ~", paste(c(rival_blocks[[rb]], P, A, Tr, K), collapse = " + "), "|", fe))
      m <- feols(fm, tr, fixef.rm = "none", notes = FALSE, warn = FALSE, vcov = "iid")
      masks <- if (geo == "municipality") list(MAIN = main) else list(MAIN_SUBSET = main, DIST_FULL = dfull)
      for (mk in names(masks)) {
        h <- masks[[mk]]; e <- h$relative_price_cents - predict(m, newdata = h)
        stopifnot(!anyNA(e))
        scores[[length(scores) + 1]] <- data.table(fuel_id = fuel, baseline = geo, set = set, rival_block = rb, mask = mk, fold = f,
          n = nrow(h), sse = sum(e^2), rmse = sqrt(mean(e^2)), key_sha = digest::digest(paste(sort(h$key), collapse = "\n"), algo = "sha256", serialize = FALSE))
      }
    }
  }
  message("CV done ", fuel)
}
s <- rbindlist(scores); fwrite(s, file.path(OUT, "C3_fold_scores.csv"))
# gate against Positron v3 outputs (directed road, full subsets)
g1 <- fread(file.path(V, "results/spatial_prediction_v3_blocks/fold_scores_subsets.csv"))
g2 <- fread(file.path(V, "results/spatial_prediction_v3_blocks_district/fold_scores_subsets.csv"))
ref <- rbind(g1[, baseline := "municipality"], g2[, baseline := "district"], fill = TRUE)[metric == "directed_road" &
       selected_blocks %in% c("R + P + A + T + K_type", "R + P + A + T + K_brand")]
ref[, set := fifelse(grepl("K_brand", selected_blocks), "BRAND", "TYPE")]
ref[, rival_block := fifelse(model_design == "circle", "km_circle", "km_bands")]; ref[, fuel_id := as.character(fuel_id)]
gate <- merge(s, ref[, .(fuel_id, baseline, set, rival_block, mask, fold, sse_ref = squared_error, key_ref = scoring_key_sha256)],
              by = c("fuel_id", "baseline", "set", "rival_block", "mask", "fold"))
gate[, rel := abs(sse / sse_ref - 1)]
fwrite(gate, file.path(OUT, "C3_gate.csv"))
message("gate rows ", nrow(gate), " max rel ", signif(max(gate$rel), 3), " keys equal ", all(gate$key_sha == gate$key_ref))
stopifnot(nrow(gate) == 240L, max(gate$rel) < 1e-9, all(gate$key_sha == gate$key_ref))
w <- dcast(s, fuel_id + baseline + set + mask + fold ~ rival_block, value.var = "rmse")
cmp <- rbindlist(list(
  w[, .(contrast = "MAIN min_circle - osrmkm_circle", d = min_circle - osrmkm_circle), by = .(fuel_id, baseline, set, mask, fold)],
  w[, .(contrast = "MAIN min_fine_bands - osrmkm_bands", d = min_fine_bands - osrmkm_bands), by = .(fuel_id, baseline, set, mask, fold)],
  w[, .(contrast = "MAIN min_coarse_bands - osrmkm_bands", d = min_coarse_bands - osrmkm_bands), by = .(fuel_id, baseline, set, mask, fold)],
  w[, .(contrast = "control osrmkm_circle - km_circle(D076)", d = osrmkm_circle - km_circle), by = .(fuel_id, baseline, set, mask, fold)],
  w[, .(contrast = "control osrmkm_bands - km_bands(D076)", d = osrmkm_bands - km_bands), by = .(fuel_id, baseline, set, mask, fold)],
  w[, .(contrast = "info min_fine_bands - km_bands(D076)", d = min_fine_bands - km_bands), by = .(fuel_id, baseline, set, mask, fold)]))
summ <- cmp[, .(mean_diff_cents = mean(d), sd_diff_folds = sd(d), folds = .N, rule_minutes_better = mean(d) < -sd(d)), by = .(fuel_id, baseline, set, mask, contrast)]
fwrite(summ, file.path(OUT, "C3_summary.csv")); print(summ)
jsonlite::write_json(list(created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), kstar_fine_index = kstar, kstar_minutes = FINE[kstar],
  code_sha256 = digest::digest(file = file.path(V, "code/tt_cv.R"), algo = "sha256")), file.path(OUT, "manifest_C3.json"), auto_unbox = TRUE)
