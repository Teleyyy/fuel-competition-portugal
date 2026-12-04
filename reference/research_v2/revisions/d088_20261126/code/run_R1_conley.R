.libPaths(c("<R_USER_LIBRARY>",.libPaths()))
setwd("<PROJECT_ROOT>")
suppressPackageStartupMessages({library(fixest);library(data.table);library(jsonlite);library(digest)})
setFixest_nthreads(2);setDTthreads(2)
V <- "<D088_BUILD_WORKSPACE>"
# R1 (D-078/D-080): Conley 5/10 km for the headline grid. Spec: specification/R1_conley_frozen.json.
# Run from repo root: Rscript research_v2/code/run_R1_conley.R
suppressPackageStartupMessages({library(data.table); library(fixest)})
V <- "<D088_BUILD_WORKSPACE>"
spec <- file.path(V, "specification/R1_conley_frozen.json")
spec_hash <- digest::digest(file = spec, algo = "sha256")
stopifnot(spec_hash == strsplit(readLines(file.path(V, "specification/R1_conley_frozen.sha256")), " ")[[1]][1])
out <- file.path(V, "results/R1_conley_v1")
if (dir.exists(out)) stop("Output exists; choose a new version.")
dir.create(out, recursive = TRUE)
file.copy(file.path(V, "code/run_R1_conley.R"), file.path(out, "executed_run_R1_conley.R"))
d <- as.data.table(arrow::read_parquet(file.path(V, "data/annual_common_sample.parquet")))
counts <- as.data.table(arrow::read_parquet(file.path(V, "data/rival_counts_unified.parquet")))
d[, fuel_id := as.character(fuel_id)]; counts[, fuel_id := as.character(fuel_id)]
keys <- c("research_site_id", "year", "fuel_id")
key_hash <- function(x) { z <- copy(x[, ..keys]); setorderv(z, keys)
  digest::digest(paste0(paste(z[, do.call(paste, c(.SD, sep = "|"))], collapse = "\n"), "\n"), algo = "sha256", serialize = FALSE) }
for (column in c(paste0("pop_ring_", c("0_1", "1_2_5", "2_5_5", "5_10", "10_20", "20_40"), "km"),
                 "traffic_max_lv_adt_250m", "traffic_mean_lv_adt_2500m")) d[, (paste0("l_", column)) := log1p(get(column))]
groups <- list(basic = c("other", "same", "unknown"),
               extended = c("other_supermarket", "other_non_supermarket", "same", "unknown_extended"))
reg <- fread(file.path(V, "results/primary_execution_v1/model_registry.csv"))
reg[, fuel_id := as.character(fuel_id)]
coef_main <- fread(file.path(V, "results/primary_execution_v1/all_coefficients.csv"))
sel <- reg[metric == "euclidean" & form == "raw" & step %in% c("S3", "S5") &
           (model_design == "bands" | radius_km %in% c(1, 2.5))]
stopifnot(nrow(sel) == 24L, all(sel$status == "ESTIMATED"))
settings <- ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
gate <- list(); res <- list(); eig <- list(); warn <- list()
for (i in seq_len(nrow(sel))) {
  s <- sel[i]
  base <- copy(d[fuel_id == s$fuel_id])
  cc <- counts[fuel_id == s$fuel_id & metric == "euclidean"][base[, ..keys], on = keys, nomatch = 0L]
  vars <- groups[[s$composition]]
  wide <- dcast(cc, research_site_id + year + fuel_id ~ band, value.var = c(paste0("n_", vars), paste0("cum_", vars)))
  x <- merge(base, wide, by = keys, all.x = TRUE, sort = FALSE)
  fit <- feols(as.formula(s$formula), x, vcov = ~municipality, ssc = settings, fixef.rm = "none", notes = FALSE, warn = FALSE)
  cm <- coef_main[model_id == s$model_id & status == "ESTIMATED"]
  b <- coef(fit); se <- se(fit)
  g <- data.table(model_id = s$model_id, nobs_refit = nobs(fit), nobs_saved = s$nobs,
                  key_match = key_hash(x) == s$sample_key_sha256,
                  max_coef_diff = max(abs(b[cm$term] - cm$estimate)),
                  max_rel_se_diff = max(abs(se[cm$term] / cm$std_error - 1)))
  g[, pass := nobs_refit == nobs_saved & key_match & max_coef_diff <= 1e-8 & max_rel_se_diff <= 1e-6]
  gate[[i]] <- g
  if (!g$pass) { fwrite(rbindlist(gate), file.path(out, "replication_gate.csv")); stop("Gate failed: ", s$model_id) }
  rival <- cm[role == "rival", term]
  for (cut in c(5, 10)) {
    V_c <- withCallingHandlers(
      as.matrix(vcov_conley(fit, lat = ~lat, lon = ~lon, cutoff = cut, distance = "spherical", ssc = settings, vcov_fix = FALSE)),
      warning = function(w) { warn[[length(warn) + 1L]] <<- data.table(model_id = s$model_id, cutoff_km = cut, message = conditionMessage(w)); invokeRestart("muffleWarning") })
    ev <- eigen((V_c + t(V_c)) / 2, symmetric = TRUE, only.values = TRUE)$values
    tol <- 1e-8 * max(abs(ev))
    eig[[length(eig) + 1L]] <- data.table(model_id = s$model_id, cutoff_km = cut, min_eigen = min(ev), max_eigen = max(ev),
                                          negative = sum(ev < 0), material_non_psd = min(ev) < -tol)
    vr <- diag(V_c)[rival]
    r <- data.table(model_id = s$model_id, fuel_id = s$fuel_id, composition = s$composition, step = s$step,
                    model_design = s$model_design, radius_km = s$radius_km, cutoff_km = cut, term = rival,
                    estimate = unname(b[rival]), se_municipality = unname(se[rival]),
                    p_municipality = cm[match(rival, term), p_value],
                    ci_low_municipality = cm[match(rival, term), ci95_low], ci_high_municipality = cm[match(rival, term), ci95_high],
                    var_conley = unname(vr))
    r[, se_conley := sqrt(pmax(var_conley, 0))]
    r[, `:=`(ci_low_conley = estimate - qnorm(.975) * se_conley, ci_high_conley = estimate + qnorm(.975) * se_conley,
             p_conley = 2 * pnorm(-abs(estimate / se_conley)), se_ratio_conley_to_municipality = se_conley / se_municipality,
             conley_variance_negative = var_conley < 0, material_non_psd_matrix = min(ev) < -tol)]
    r[, p_holm_conley_family := p.adjust(p_conley, "holm")]
    res[[length(res) + 1L]] <- r
  }
  message("R1 done ", i, "/24 ", s$model_id)
}
fwrite(rbindlist(gate), file.path(out, "replication_gate.csv"))
fwrite(rbindlist(res), file.path(out, "conley_coefficients.csv"))
fwrite(rbindlist(eig), file.path(out, "eigenvalues.csv"))
fwrite(if (length(warn)) rbindlist(warn) else data.table(model_id = character(), cutoff_km = numeric(), message = character()),
       file.path(out, "warnings.csv"))
files <- list.files(out, full.names = TRUE)
jsonlite::write_json(list(created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), spec_sha256 = spec_hash,
  inputs = list(common_sample = digest::digest(file = file.path(V, "data/annual_common_sample.parquet"), algo = "sha256"),
                rival_counts = digest::digest(file = file.path(V, "data/rival_counts_unified.parquet"), algo = "sha256")),
  outputs = lapply(files, function(p) list(path = basename(p), sha256 = digest::digest(file = p, algo = "sha256"))),
  R = R.version.string, fixest = as.character(packageVersion("fixest"))), file.path(out, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
