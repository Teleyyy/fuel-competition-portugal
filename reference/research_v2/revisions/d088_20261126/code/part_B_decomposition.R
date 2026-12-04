.libPaths(c("<R_USER_LIBRARY>",.libPaths()))
setwd("<PROJECT_ROOT>")
suppressPackageStartupMessages({library(fixest);library(data.table);library(jsonlite);library(digest)})
setFixest_nthreads(2);setDTthreads(2)
V <- "<D088_BUILD_WORKSPACE>"
.libPaths(c("<R_USER_LIBRARY>",.libPaths()))
setwd("<PROJECT_ROOT>")
# Audit repair: frozen eligible rows retained identically in all three OLS fits.
# Separate outputs; canonical original results remain preserved pending descendant rebuild.
# Part B (D-078) b) sequential level decomposition by fuel-year.
# Spec: research_v2/specification/part_B_frozen.json. Run from repo root:
#   Rscript research_v2/code/part_B_decomposition.R
suppressPackageStartupMessages({library(data.table); library(fixest)})
V <- "<D088_BUILD_WORKSPACE>"
spec <- file.path(V, "specification/part_B_frozen.json")
stopifnot(digest::digest(file = spec, algo = "sha256") ==
          strsplit(readLines(file.path(V, "specification/part_B_frozen.sha256")), " ")[[1]][1])
out <- "<D088_BUILD_WORKSPACE>/results/part_B_v1"
dir.create(out,recursive=TRUE,showWarnings=FALSE)
panel_path <- file.path(V, "data/part_B/weekly_panel.parquet")
p <- as.data.table(arrow::read_parquet(panel_path, col_select = c("research_site_id", "fuel_id", "week", "year",
       "price_cents", "fresh", "fresh_pair", "brand_identity", "brand_category")))
sy <- p[, .(fresh_tuesdays = sum(fresh), fresh_pairs = sum(fresh_pair, na.rm = TRUE),
            brand_identity = brand_identity[1], n_id = uniqueN(brand_identity)), by = .(fuel_id, research_site_id, year)]
stopifnot(all(sy$n_id == 1L))
sy[, min_n := fifelse(year == 2026L, 13L, 26L)]
sy[, lvl_ok := fresh_tuesdays >= min_n & !is.na(brand_identity)]
sy[, dyn_ok := fresh_pairs >= min_n & !is.na(brand_identity)]
const <- sy[year %between% c(2019L, 2025L), .(k = sum(dyn_ok) == 7L & uniqueN(brand_identity) == 1L),
            by = .(fuel_id, research_site_id)][k == TRUE, .(fuel_id, research_site_id)]
d <- merge(p[fresh == TRUE], sy[, .(fuel_id, research_site_id, year, lvl_ok)], by = c("fuel_id", "research_site_id", "year"))
d <- d[lvl_ok == TRUE]
d[, spell := paste(research_site_id, brand_identity, sep = "|")]
res <- list()
for (panel_tag in c("main", "constant_2019_2025")) {
  dd <- if (panel_tag == "main") d else merge(d, const, by = c("fuel_id", "research_site_id"))
  for (f in c("2101", "3201")) for (y in sort(unique(dd$year))) {
    x <- dd[fuel_id == f & year == y]
    if (!nrow(x)) next
    m1 <- feols(price_cents ~ 1 | week, x, fixef.rm = "none", notes = FALSE, warn = FALSE)
    m2 <- feols(price_cents ~ 1 | brand_category^week, x, fixef.rm = "none", notes = FALSE, warn = FALSE)
    m3 <- feols(price_cents ~ 1 | brand_category^week + spell, x, fixef.rm = "none", notes = FALSE, warn = FALSE)
    stopifnot(nobs(m1)==nrow(x),nobs(m2)==nrow(x),nobs(m3)==nrow(x))
    r <- c(r2(m1, "r2"), r2(m2, "r2"), r2(m3, "r2"))
    res[[length(res) + 1L]] <- data.table(panel = panel_tag, fuel_id = f, year = y, partial_year = y == 2026L,
      observations = nrow(x), n_m1=nobs(m1), n_m2=nobs(m2), n_m3=nobs(m3), sites = uniqueN(x$research_site_id), spells = uniqueN(x$spell),
      brand_categories = uniqueN(x$brand_category), weeks = uniqueN(x$week),
      total_variance = var(x$price_cents) * (nrow(x) - 1) / nrow(x),
      share_common_week = r[1], share_brand_week = r[2] - r[1], share_persistent_site = r[3] - r[2], share_residual = 1 - r[3],
      within_week_share_brand_week = (r[2] - r[1]) / (1 - r[1]),
      within_week_share_persistent_site = (r[3] - r[2]) / (1 - r[1]),
      within_week_share_residual = (1 - r[3]) / (1 - r[1]),
      sd_within_week_cents = sqrt(var(x$price_cents) * (1 - r[1])))
  }
}
res <- rbindlist(res)
fwrite(res, file.path(out, "decomposition_by_year.csv"))
mf <- file.path(out, "manifest_decomposition.json")
jsonlite::write_json(list(created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  spec_sha256 = digest::digest(file = spec, algo = "sha256"),
  code_sha256 = digest::digest(file = "<HISTORICAL_WORKSPACE>/audit_20261121/part_B_decomposition_same_sample.R", algo = "sha256"),
  panel_sha256 = digest::digest(file = panel_path, algo = "sha256"),
  output_sha256 = digest::digest(file = file.path(out, "decomposition_by_year.csv"), algo = "sha256"),
  order = "M1 week FE; M2 brand_category x week FE; M3 + site x brand_identity spell FE; sequential R2 increments",
  R = R.version.string, fixest = as.character(packageVersion("fixest"))), mf, pretty = TRUE, auto_unbox = TRUE)
print(res[, .(panel, fuel_id, year, n = observations, wk = round(share_common_week, 3), bw = round(share_brand_week, 4),
              site = round(share_persistent_site, 4), resid = round(share_residual, 4),
              ww_site = round(within_week_share_persistent_site, 3), sdw = round(sd_within_week_cents, 2))])
