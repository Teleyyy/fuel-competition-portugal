# D-085 travel-time extension: estimation (C1 profiles, C5 sensitivity, C6 matched-reach stacked tests, Conley headline,
# C3 prediction race; C2 invariance and C4 authority screen run only when results/travel_time_v1/sites_urban.csv exists).
# Spec: research_v2/specification/TT_travel_time_frozen.json + TT_amendment_1_pre_result.json (D-086: km reference = OSRM km). Run from repo root: Rscript research_v2/code/tt_estimate.R
suppressPackageStartupMessages({library(data.table); library(fixest)})
V <- "research_v2"; TT <- file.path(V, "results/travel_time_v1")
spec <- file.path(V, "specification/TT_travel_time_frozen.json")
stopifnot(digest::digest(file = spec, algo = "sha256") == strsplit(readLines(file.path(V, "specification/TT_travel_time_frozen.sha256")), " ")[[1]][1])
OUT <- file.path(TT, "estimates"); dir.create(OUT, showWarnings = FALSE)
ssc_ <- ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
FINE <- c(1, 2, 3, 4, 5, 6, 7.5, 10, 12.5, 15, 20); COARSE <- c(1, 5, 10, 15, 20, 25, 30)
EXT <- c("other_supermarket", "other_non_supermarket", "same", "unknown_extended")
BAS <- c("other", "same", "unknown")
pop <- paste0("l_pop_ring_", c("0_1", "1_2_5", "2_5_5", "5_10", "10_20", "20_40"), "km")
ctrl3 <- c(pop, "a_junction", "ctrl_on_carriageway", "ctrl_via_junction", "l_traffic_max_lv_adt_250m", "l_traffic_mean_lv_adt_2500m")
counts <- as.data.table(arrow::read_parquet(file.path(TT, "rival_counts_tt.parquet")))
counts[, fuel_id := as.character(fuel_id)]
kmt <- fread(file.path(TT, "matched_km_thresholds.csv"))
urban_file <- file.path(TT, "sites_urban.csv"); has_urban <- file.exists(urban_file)
frame <- function(fuel) {
  x <- as.data.table(arrow::read_parquet(file.path(V, "data/model_frames", paste0(fuel, "_directed_road.parquet"))))
  x[, fuel_id := as.character(fuel_id)]
  for (v in c(paste0("pop_ring_", c("0_1", "1_2_5", "2_5_5", "5_10", "10_20", "20_40"), "km"), "traffic_max_lv_adt_250m", "traffic_mean_lv_adt_2500m"))
    x[, (paste0("l_", v)) := log1p(get(v))]
  if (has_urban) x <- merge(x, fread(urban_file)[, .(research_site_id, urban = as.integer(urban))], by = "research_site_id", all.x = TRUE)
  x
}
add_metric <- function(x, met, tag) {
  w <- counts[counts$metric == met]
  stopifnot(nrow(w) > 0)
  cols <- c(paste0("n_", c(EXT, BAS)), paste0("cum_", c(EXT, BAS)))
  wide <- dcast(w, research_site_id + year + fuel_id ~ band, value.var = intersect(cols, names(w)))
  setnames(wide, setdiff(names(wide), c("research_site_id", "year", "fuel_id")), paste0(tag, setdiff(names(wide), c("research_site_id", "year", "fuel_id"))))
  y <- merge(x, wide, by = c("research_site_id", "year", "fuel_id"), all.x = FALSE)
  stopifnot(nrow(y) == nrow(x)); y
}
wsd <- function(x, v) { z <- x[[v]] - ave(x[[v]], x$municipality, x$year); sd(z) }
fe_of <- function(step, geo = "municipality") if (step == "S5") paste0(geo, "^year + brand_record_year") else paste0(geo, "^year")
coef_rows <- function(fit, x, terms, meta) {
  ct <- as.data.table(coeftable(fit), keep.rownames = "term")[term %in% terms]
  setnames(ct, c("term", "estimate", "se", "t", "p"))
  ct[, within_sd := vapply(term, function(v) wsd(x, v), 0)]
  ct[, `:=`(ci_low = estimate - qt(.975, fitstat(fit, "g")[[1]] - 1) * se, ci_high = estimate + qt(.975, fitstat(fit, "g")[[1]] - 1) * se)]
  cbind(as.data.table(meta), ct)
}
fit <- function(x, rhs, fe) feols(as.formula(paste("relative_price_cents ~", paste(rhs, collapse = " + "), "|", fe)), x,
                                    cluster = ~municipality, ssc = ssc_, fixef.rm = "none", notes = FALSE, warn = FALSE)

res <- list(); fits_meta <- list()
for (fuel in c("2101", "3201")) {
  base <- frame(fuel)
  # ---------- C1/C5: band and cumulative profiles in minutes (and km directed road refit) ----------
  for (metric in c("osrmkm_d076", "min_fine_P1", "min_coarse_P1", "min_fine_P2", "min_coarse_P2", "min_fine_P3", "min_coarse_P3", "min_fine_P1sym", "min_coarse_P1sym")) {
    K <- if (grepl("fine", metric)) length(FINE) else if (grepl("coarse", metric)) length(COARSE) else 20L
    x <- add_metric(base, metric, "m_")
    for (step in c("S3", "S5")) {
      terms <- unlist(lapply(EXT, function(g) paste0("m_n_", g, "_", 1:K)))
      f <- fit(x, c(terms, ctrl3), fe_of(step))
      res[[length(res) + 1]] <- coef_rows(f, x, terms, list(comparison = "C1_bands", fuel_id = fuel, metric = metric, step = step, nobs = nobs(f)))
      for (k in 1:K) {
        tk <- paste0("m_cum_", EXT, "_", k)
        f <- fit(x, c(tk, ctrl3), fe_of(step))
        res[[length(res) + 1]] <- coef_rows(f, x, tk, list(comparison = "C1_cumulative", fuel_id = fuel, metric = metric, step = step, nobs = nobs(f), threshold_index = k))
      }
    }
  }
  for (step in c("S3", "S5")) {   # km directed-road extended bands, same code (compared with primary_execution_v1 as a gate)
    terms <- unlist(lapply(EXT, function(g) paste0("n_", g, "_", 1:20)))
    f <- fit(base, c(terms, ctrl3), fe_of(step))
    res[[length(res) + 1]] <- coef_rows(f, base, terms, list(comparison = "C1_bands", fuel_id = fuel, metric = "km_directed_road_D076", step = step, nobs = nobs(f)))
    for (k in c(2L, 5L)) {   # D-086 control: existing-km circles 1 and 2.5 km, to set next to OSRM-km circles
      tk <- paste0("cum_", EXT, "_", k); f <- fit(base, c(tk, ctrl3), fe_of(step))
      res[[length(res) + 1]] <- coef_rows(f, base, tk, list(comparison = "C1_cumulative", fuel_id = fuel, metric = "km_directed_road_D076", step = step, nobs = nobs(f), threshold_index = k))
    }
  }
  # ---------- C6: stacked minutes vs matched km ----------
  for (grid in c("fine", "coarse")) for (prof in c("P1", "P2")) {
    K <- if (grid == "fine") length(FINE) else length(COARSE); gval <- grid
    xm <- add_metric(base, paste0("min_", grid, "_", prof), "m_"); xm <- add_metric(xm, paste0("kmmatched_", grid), "k_")
    for (step in c("S3", "S5")) for (design in c("bands", "cumulative")) {
      eqs <- if (design == "bands") list(list(id = "min", pre = "m_n_", ks = 1:K), list(id = "km", pre = "k_n_", ks = 1:K)) else
        c(lapply(1:K, function(k) list(id = paste0("min", k), pre = "m_cum_", ks = k)), lapply(1:K, function(k) list(id = paste0("km", k), pre = "k_cum_", ks = k)))
      st <- rbindlist(lapply(eqs, function(e) {
        z <- copy(xm[, c("research_site_id", "year", "municipality", "relative_price_cents", "brand_record_year", ctrl3), with = FALSE])
        z[, eq := e$id]
        for (g in EXT) for (k in e$ks) z[, (paste0("s_", g, "_", k, "__", e$id)) := xm[[paste0(e$pre, g, "_", k)]]]
        z
      }), fill = TRUE)
      sc <- grep("^s_", names(st), value = TRUE); for (v in sc) st[is.na(get(v)), (v) := 0]
      for (v in ctrl3) for (e in unique(st$eq)) st[, (paste0(v, "__", e)) := fifelse(eq == e, get(v), 0)]
      cc <- unlist(lapply(unique(st$eq), function(e) paste0(ctrl3, "__", e)))
      fe <- if (step == "S5") "municipality^year^eq + brand_record_year^eq" else "municipality^year^eq"
      f <- feols(as.formula(paste("relative_price_cents ~", paste(c(sc, cc), collapse = " + "), "|", fe)), st, cluster = ~municipality,
                 ssc = ssc_, fixef.rm = "none", notes = FALSE, warn = FALSE)
      b <- coef(f); Vc <- vcov(f); G <- fitstat(f, "g")[[1]]
      for (g in c("other_supermarket", "other_non_supermarket")) {
        pr <- if (design == "bands") lapply(1:K, function(k) c(paste0("s_", g, "_", k, "__min"), paste0("s_", g, "_", k, "__km"))) else
          lapply(1:K, function(k) c(paste0("s_", g, "_", k, "__min", k), paste0("s_", g, "_", k, "__km", k)))
        ok <- vapply(pr, function(p) all(p %in% names(b)), TRUE)
        R <- t(vapply(pr[ok], function(p) { r <- setNames(rep(0, length(b)), names(b)); r[p[1]] <- 1; r[p[2]] <- -1; r }, numeric(length(b))))
        d <- as.numeric(R %*% b); vd <- diag(R %*% Vc %*% t(R)); pv <- 2 * pt(-abs(d / sqrt(vd)), G - 1)
        W <- as.numeric(t(d) %*% solve(R %*% Vc %*% t(R), d)); q <- nrow(R)
        pW <- pf(W / q, q, G - 1, lower.tail = FALSE)
        tt <- data.table(comparison = "C6_pairs", fuel_id = fuel, grid = grid, profile = prof, step = step, design = design, group = g,
                         k = which(ok), t_min = (if (grid == "fine") FINE else COARSE)[which(ok)],
                         km_matched = kmt[kmt$grid == gval][order(t), km][which(ok)],
                         beta_min = b[vapply(pr[ok], `[`, "", 1)], beta_km = b[vapply(pr[ok], `[`, "", 2)], diff = d, se_diff = sqrt(vd), p = pv,
                         within_sd_min = vapply(pr[ok], function(p) wsd(st[eq == sub(".*__", "", p[1])], p[1]), 0),
                         within_sd_km = vapply(pr[ok], function(p) wsd(st[eq == sub(".*__", "", p[2])], p[2]), 0),
                         joint_wald_F = W / q, joint_df = q, joint_p = pW, nobs_stacked = nobs(f), clusters = G)
        res[[length(res) + 1]] <- tt
      }
    }
  }
  # ---------- Conley headline: cumulative fine isochrones matched to 1 km and 2.5 km ----------
  ks <- unique(sapply(c(1, 2.5), function(target) kmt[kmt$grid == "fine"][order(t)][, which.min(abs(km - target))]))
  x <- add_metric(base, "min_fine_P1", "m_")
  for (k in ks) for (step in c("S3", "S5")) {
    tk <- paste0("m_cum_", EXT, "_", k); f <- fit(x, c(tk, ctrl3), fe_of(step))
    for (cut in c(5, 10)) {
      Vc <- vcov_conley(f, lat = ~lat, lon = ~lon, cutoff = cut, distance = "spherical", ssc = ssc_, vcov_fix = FALSE)
      ev <- min(eigen((Vc + t(Vc)) / 2, only.values = TRUE)$values)
      raw_var <- diag(Vc)[tk]; se <- rep(NA_real_, length(raw_var)); names(se) <- names(raw_var); valid_var <- is.finite(raw_var) & raw_var > 0; se[valid_var] <- sqrt(raw_var[valid_var])
      res[[length(res) + 1]] <- data.table(comparison = "conley_headline", fuel_id = fuel, metric = "min_fine_P1", step = step, threshold_index = k,
        t_min = FINE[k], term = tk, estimate = coef(f)[tk], se_municipality = se(f)[tk], se_conley = se, cutoff_km = cut,
        p_conley = 2 * pnorm(-abs(coef(f)[tk] / se)), raw_variance = raw_var, inference_status = ifelse(valid_var, "FINITE_DIAGONAL_CHECK_FULL_MATRIX", "UNAVAILABLE_NONPOSITIVE_VARIANCE"), min_eigen = ev)
    }
  }
  message("done core ", fuel)
}
all <- rbindlist(res, fill = TRUE)
fwrite(all, file.path(OUT, "tt_estimates_core.csv"))
c6 <- all[comparison == "C6_pairs"]
c6[, p_holm_grid := p.adjust(p, "holm"), by = .(fuel_id, grid, profile, step, design, group)]
joint <- unique(c6[, .(fuel_id, grid, profile, step, design, group, joint_wald_F, joint_df, joint_p, nobs_stacked, clusters)])
joint[, joint_p_holm_grid := p.adjust(joint_p, "holm"), by = .(grid, profile)]
fwrite(c6, file.path(OUT, "C6_pairs.csv")); fwrite(joint, file.path(OUT, "C6_joint.csv"))
jsonlite::write_json(list(created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), has_urban = has_urban,
  spec_sha256 = digest::digest(file = spec, algo = "sha256"), code_sha256 = digest::digest(file = file.path(V, "code/tt_estimate.R"), algo = "sha256"),
  counts_sha256 = digest::digest(file = file.path(TT, "rival_counts_tt.parquet"), algo = "sha256"),
  R = R.version.string, fixest = as.character(packageVersion("fixest"))), file.path(OUT, "manifest_core.json"), auto_unbox = TRUE, pretty = TRUE)
message("core estimates written")
