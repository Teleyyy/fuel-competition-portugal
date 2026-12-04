# D-085/D-086 urban-dependent steps for three classifications (+variants):
#   C2 metric-invariance test (km = OSRM P1 km, 20 D-076 bands; minutes fine/coarse under P1, P2, P3),
#   C4 authority-style fascia screen (P1, P2, P3), REACH input: median P1 minutes at 1.5 km OSRM road distance (urban/rural).
# Input: results/travel_time_v1/sites_classifications.csv (tt_urban_classes.R). Run from repo root: Rscript research_v2/code/tt_urban_steps.R
suppressPackageStartupMessages({library(data.table); library(fixest)})
V <- "research_v2"; TT <- file.path(V, "results/travel_time_v1"); OUT <- file.path(TT, "estimates"); dir.create(OUT, showWarnings = FALSE)
cls_all <- fread(file.path(TT, "sites_classifications.csv"))
CLS <- c(tipau = "urban_tipau", tipau_var = "urban_tipau_var", degurba = "urban_degurba", degurba_var = "urban_degurba_var",
         grid = "urban_grid", grid_var = "urban_grid_var")
ssc_ <- ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
pop <- paste0("pop_ring_", c("0_1", "1_2_5", "2_5_5", "5_10", "10_20", "20_40"), "km")
ctrl3 <- c(paste0("l_", pop), "a_junction", "ctrl_on_carriageway", "ctrl_via_junction", "l_traffic_max_lv_adt_250m", "l_traffic_mean_lv_adt_2500m")
counts <- as.data.table(arrow::read_parquet(file.path(TT, "rival_counts_tt.parquet"))); counts[, fuel_id := as.character(fuel_id)]
fas <- fread(file.path(TT, "fascia_counts.csv")); fas[, fuel_id := as.character(fuel_id)]
wide <- function(met, tag) {
  w <- counts[counts$metric == met]
  z <- dcast(w, research_site_id + year + fuel_id ~ band, value.var = c("n_other", "n_same", "n_unknown"))
  setnames(z, setdiff(names(z), c("research_site_id", "year", "fuel_id")), paste0(tag, setdiff(names(z), c("research_site_id", "year", "fuel_id")))); z
}
fe_of <- function(step) if (step == "S5") "municipality^year + brand_record_year" else "municipality^year"
specs <- list(km_osrm = list(tag = "k_", K = 20, met = "osrmkm_d076"))
for (pr in c("P1", "P2", "P3")) for (g in c("fine", "coarse"))
  specs[[paste0(g, "_", pr)]] <- list(tag = paste0("m", g, pr, "_"), K = if (g == "fine") 11 else 7, met = paste0("min_", g, "_", pr))
c2 <- list(); c4 <- list(); c4d <- list(); coefs <- list()
for (fuel in c("2101", "3201")) {
  x <- as.data.table(arrow::read_parquet(file.path(V, "data/model_frames", paste0(fuel, "_directed_road.parquet"))))
  x[, fuel_id := as.character(fuel_id)]
  for (n in c(pop, "traffic_max_lv_adt_250m", "traffic_mean_lv_adt_2500m")) x[, (paste0("l_", n)) := log1p(get(n))]
  x <- merge(x, cls_all[, c("research_site_id", unname(CLS)), with = FALSE], by = "research_site_id")
  for (sn in names(specs)) {
    sp <- specs[[sn]]; y <- merge(x, wide(sp$met, sp$tag), by = c("research_site_id", "year", "fuel_id"))
    stopifnot(nrow(y) == nrow(x))
    oth <- paste0(sp$tag, "n_other_", 1:sp$K)
    for (cn in names(CLS)) {
      y[, urban := get(CLS[[cn]])]; stopifnot(!anyNA(y$urban))
      for (v in oth) y[, (paste0(v, "_x_urban")) := get(v) * urban]
      inter <- paste0(oth, "_x_urban")
      rhs <- c(oth, inter, paste0(sp$tag, "n_same_", 1:sp$K), paste0(sp$tag, "n_unknown_", 1:sp$K), "urban", ctrl3)
      for (step in c("S3", "S5")) {
        f <- feols(as.formula(paste("relative_price_cents ~", paste(rhs, collapse = " + "), "|", fe_of(step))), y, cluster = ~municipality,
                   ssc = ssc_, fixef.rm = "none", notes = FALSE, warn = FALSE)
        ok <- intersect(inter, names(coef(f)))
        b <- coef(f)[ok]; Vc <- vcov(f)[ok, ok]; G <- fitstat(f, "g")[[1]]
        W <- as.numeric(t(b) %*% solve(Vc, b)); q <- length(ok)
        c2[[length(c2) + 1]] <- data.table(classification = cn, fuel_id = fuel, metric = sn, step = step, wald_F = W / q, df1 = q, df2 = G - 1,
          wald_p = pf(W / q, q, G - 1, lower.tail = FALSE), dropped_interactions = length(inter) - q, nobs = nobs(f), urban_share = mean(y$urban))
        ct <- as.data.table(coeftable(f), keep.rownames = "term")[term %in% c(oth, ok)]; setnames(ct, c("term", "estimate", "se", "t", "p"))
        coefs[[length(coefs) + 1]] <- cbind(data.table(classification = cn, fuel_id = fuel, metric = sn, step = step), ct)
      }
    }
  }
  for (pr in c("P1", "P2", "P3")) for (cn in names(CLS)) {
    y <- merge(x, fas[profile == pr, .(research_site_id, year, fuel_id, fascias_10, fascias_20)], by = c("research_site_id", "year", "fuel_id"))
    y[, urban := get(CLS[[cn]])]
    y[, grp := fifelse(type_l1_record_year == "hypermarket", "supermarket (20 min)", fifelse(urban == 1, "urban (10 min)", "rural (20 min)"))]
    y[, rival_fascias := fifelse(grp == "urban (10 min)", fascias_10, fascias_20)]
    for (gg in c("all", unique(y$grp))) {
      z <- if (gg == "all") y else y[grp == gg]
      c4d[[length(c4d) + 1]] <- z[, .(classification = cn, fuel_id = fuel, profile = pr, group = gg, n = .N, mean = mean(rival_fascias),
        p10 = quantile(rival_fascias, .1), median = median(rival_fascias), p90 = quantile(rival_fascias, .9), share_lt4 = mean(rival_fascias < 4))]
    }
    for (step in c("S3", "S5")) {
      f <- feols(as.formula(paste("relative_price_cents ~ rival_fascias +", paste(ctrl3, collapse = " + "), "|", fe_of(step))), y,
                 cluster = ~municipality, ssc = ssc_, fixef.rm = "none", notes = FALSE, warn = FALSE)
      ct <- coeftable(f)["rival_fascias", ]
      c4[[length(c4) + 1]] <- data.table(classification = cn, fuel_id = fuel, profile = pr, step = step, beta = ct[1], se = ct[2], p = ct[4],
        nobs = nobs(f), within_sd = sd(y$rival_fascias - ave(y$rival_fascias, y$municipality, y$year)))
    }
  }
  message("urban steps done ", fuel)
}
c2 <- rbindlist(c2); c2[, profile := fifelse(metric == "km_osrm", "km", sub(".*_", "", metric))]
for (pr in c("P1", "P2", "P3")) c2[metric == "km_osrm" | profile == pr, (paste0("holm_", pr)) := p.adjust(wald_p, "holm"), by = classification]
fwrite(c2, file.path(OUT, "C2_invariance.csv")); fwrite(rbindlist(coefs), file.path(OUT, "C2_coefficients.csv"))
fwrite(rbindlist(c4), file.path(OUT, "C4_screen_regressions.csv")); fwrite(rbindlist(c4d), file.path(OUT, "C4_screen_distribution.csv"))
# REACH input: median P1 minutes at 1.0 and 1.5 km OSRM distance by classification (focal = common-sample sites)
m <- fread(file.path(TT, "matrix_P1.csv"), select = c("origin", "duration_s", "distance_m"))
foc <- unique(as.data.table(arrow::read_parquet(file.path(V, "data/annual_common_sample.parquet"), col_select = "research_site_id")))
m <- m[origin %in% foc$research_site_id]
m <- merge(m, cls_all[, c("research_site_id", unname(CLS)), with = FALSE], by.x = "origin", by.y = "research_site_id")
reach <- rbindlist(lapply(names(CLS), function(cn) m[, .(classification = cn,
  min_at_1km = median(duration_s[distance_m %between% c(950, 1050)]) / 60, min_at_1_5km = median(duration_s[distance_m %between% c(1425, 1575)]) / 60,
  pairs_1_5km = sum(distance_m %between% c(1425, 1575))), by = .(urban = get(CLS[[cn]]))]))
fwrite(reach, file.path(OUT, "REACH_minutes_at_km.csv"))
jsonlite::write_json(list(created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), classifications = CLS,
  code_sha256 = digest::digest(file = file.path(V, "code/tt_urban_steps.R"), algo = "sha256"),
  classifications_sha256 = digest::digest(file = file.path(TT, "sites_classifications.csv"), algo = "sha256")), file.path(OUT, "manifest_urban.json"), auto_unbox = TRUE, pretty = TRUE)
print(c2[metric %in% c("km_osrm", "fine_P1", "coarse_P1")]); print(reach)
