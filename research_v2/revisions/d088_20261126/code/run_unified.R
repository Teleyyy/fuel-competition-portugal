# D-076 unified descriptive price models. Source, then call run_unified().
run_unified <- function(version = "research_v2", mode = c("smoke", "main"),
                        fuels = c("2101", "3201"), output_name = NULL) {
  mode <- match.arg(mode)
  for (p in c("data.table", "arrow", "fixest", "digest", "jsonlite"))
    if (!requireNamespace(p, quietly = TRUE)) stop("Missing package: ", p)
  library(data.table)
  version <- normalizePath(version, winslash = "/", mustWork = TRUE)
  design_path <- file.path(version, "specification/design_D076_frozen.json")
  design <- jsonlite::fromJSON(design_path)
  design_hash <- digest::digest(file = design_path, algo = "sha256")
  expected_hash <- strsplit(readLines(file.path(version, "specification/design_D076_frozen.sha256")), " ")[[1]][1]
  stopifnot(identical(design_hash, expected_hash))
  d <- as.data.table(arrow::read_parquet(file.path(version, "data/annual_common_sample.parquet")))
  counts <- as.data.table(arrow::read_parquet(file.path(version, "data/rival_counts_unified.parquet")))
  d[, fuel_id := as.character(fuel_id)]
  counts[, fuel_id := as.character(fuel_id)]
  keys <- c("research_site_id", "year", "fuel_id")
  stopifnot(!anyDuplicated(d[, ..keys]))
  key_hash <- function(x) {
    z <- copy(x[, ..keys]); setorderv(z, keys)
    text <- paste0(paste(z[, do.call(paste, c(.SD, sep = "|"))], collapse = "\n"), "\n")
    digest::digest(text, algo = "sha256", serialize = FALSE)
  }
  preparation <- jsonlite::fromJSON(file.path(version, "diagnostics/preparation_manifest.json"))
  for (f in fuels) stopifnot(key_hash(d[fuel_id == f]) == preparation$common_sample_keys[[f]]$sha256)
  if (is.null(output_name)) output_name <- paste0(mode, "_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  output <- file.path(version, "results", output_name)
  if (dir.exists(output)) stop("Output exists; choose a new output_name.")
  dir.create(output, recursive = TRUE)
  dir.create(file.path(output, "covariance"))
  original <- file.path(version, "code/run_unified.R")
  file.copy(original, file.path(output, "executed_run_unified.R"))
  radius <- design$radii_km
  population <- paste0("pop_ring_", c("0_1", "1_2_5", "2_5_5", "5_10", "10_20", "20_40"), "km")
  access <- c("a_junction", "ctrl_on_carriageway", "ctrl_via_junction")
  traffic <- c("traffic_max_lv_adt_250m", "traffic_mean_lv_adt_2500m")
  for (column in c(population, traffic)) d[, (paste0("l_", column)) := log1p(get(column))]
  controls <- list(
    S0 = character(),
    S1 = paste0("l_", population),
    S2 = c(paste0("l_", population), access),
    S3 = c(paste0("l_", population), access, paste0("l_", traffic)),
    S4 = c(paste0("l_", population), access, paste0("l_", traffic), "i(type_l1_record_year, ref = 'oil_major')"),
    S5 = c(paste0("l_", population), access, paste0("l_", traffic))
  )
  settings <- fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
  groups <- list(
    basic = c("other", "same", "unknown"),
    extended = c("other_supermarket", "other_non_supermarket", "same", "unknown_extended"))
  metrics <- c("euclidean", "directed_road")
  forms <- c("raw", "log1p")
  steps <- names(controls)
  if (mode == "smoke") {
    fuels <- fuels[1]; metrics <- metrics[1]; forms <- forms[1]
    groups <- groups["basic"]; steps <- c("S0", "S3")
  }
  registry <- list(); result <- list(); model_counter <- 0L
  write_progress <- function() {
    reg <- rbindlist(registry, fill = TRUE)
    co <- rbindlist(result, fill = TRUE)
    if (nrow(co)) {
      co[, family_size := 6L * 20L * fifelse(composition == "basic", 3L, 4L)]
      co[, p_holm_family := NA_real_]
      co[role == "rival", p_holm_family := p.adjust(p_value, method = "holm", n = family_size[1]),
         by = .(fuel_id, composition, model_design, metric, form)]
      co[, simultaneous_critical := qt(1 - .05 / (2 * family_size), df = municipality_clusters - 1L)]
      co[, ci95_simultaneous_low := fifelse(role == "rival", estimate - simultaneous_critical * std_error, NA_real_)]
      co[, ci95_simultaneous_high := fifelse(role == "rival", estimate + simultaneous_critical * std_error, NA_real_)]
      fwrite(co, file.path(output, "all_coefficients.csv"))
    }
    fwrite(reg, file.path(output, "model_registry.csv"))
  }
  for (fuel in fuels) for (metric_value in metrics) {
    base <- copy(d[fuel_id == fuel])
    selected <- counts[fuel_id == fuel & metric == metric_value]
    selected <- selected[base[, ..keys], on = keys, nomatch = 0L]
    for (group_name in names(groups)) {
      variables <- groups[[group_name]]
      columns <- c(paste0("n_", variables), paste0("cum_", variables))
      wide <- dcast(selected, research_site_id + year + fuel_id ~ band, value.var = columns)
      sample <- merge(base, wide, by = keys, all.x = TRUE, sort = FALSE)
      stopifnot(nrow(sample) == nrow(base), !anyNA(sample[, setdiff(names(wide), keys), with = FALSE]),
                identical(key_hash(sample), key_hash(base)))
      for (form_value in forms) for (model_design in c("circle", "bands")) {
        thresholds <- if (model_design == "bands") NA_integer_ else seq_along(radius)
        if (mode == "smoke" && model_design == "circle") thresholds <- which(radius == 2.5)
        for (threshold in thresholds) for (step in steps) {
          bands <- if (model_design == "bands") seq_along(radius) else threshold
          prefix <- if (model_design == "bands") "n_" else "cum_"
          rival_columns <- unlist(lapply(variables, function(x) paste0(prefix, x, "_", bands)))
          exposure_terms <- if (form_value == "raw") rival_columns else paste0("log1p(", rival_columns, ")")
          rhs <- paste(c(exposure_terms, controls[[step]]), collapse = " + ")
          fe <- if (step == "S5") "municipality^year + brand_record_year" else "municipality^year"
          formula_text <- paste("relative_price_cents ~", rhs, "|", fe)
          id <- paste(fuel, metric_value, group_name, form_value, model_design,
                      ifelse(is.na(threshold), "all", threshold), step, sep = "__")
          started <- Sys.time()
          fit <- tryCatch(fixest::feols(as.formula(formula_text), sample, vcov = ~municipality,
                         ssc = settings, fixef.rm = "none", notes = FALSE, warn = FALSE),
                          error = function(e) e)
          model_counter <- model_counter + 1L
          meta <- data.table(model_id = id, fuel_id = fuel, metric = metric_value,
                  composition = group_name, form = form_value, model_design,
                  radius_km = if (is.na(threshold)) NA_real_ else radius[threshold],
                  step, n_input = nrow(sample), sites = uniqueN(sample$research_site_id),
                  municipality_clusters = uniqueN(sample$municipality),
                  sample_key_sha256 = key_hash(sample), formula = formula_text)
          if (inherits(fit, "error")) {
            registry[[model_counter]] <- cbind(meta, data.table(status = "FAILED", error = conditionMessage(fit)))
            result[[model_counter]] <- cbind(meta, data.table(term = exposure_terms, role = "rival", estimate = NA_real_,
                                                    std_error = NA_real_, p_value = NA_real_, status = "MODEL_FAILED"))
            next
          }
          stopifnot(nobs(fit) == nrow(sample))
          ct <- as.data.table(fixest::coeftable(fit), keep.rownames = "term")
          setnames(ct, c("term", "estimate", "std_error", "statistic", "p_value"))
          interval <- as.data.table(confint(fit, level = .95), keep.rownames = "term")
          setnames(interval, c("term", "ci95_low", "ci95_high"))
          ct <- merge(ct, interval, by = "term", all = TRUE)
          ct[, role := fifelse(term %chin% exposure_terms, "rival", "control")]
          ct[, status := "ESTIMATED"]
          absorbed <- setdiff(exposure_terms, ct$term)
          if (length(absorbed)) ct <- rbindlist(list(ct, data.table(
              term = absorbed, estimate = NA_real_, std_error = NA_real_,
              p_value = NA_real_, role = "rival", status = "ABSORBED_OR_COLLINEAR")), fill = TRUE)
          result[[model_counter]] <- cbind(meta[rep(1L, nrow(ct))], ct)
          registry[[model_counter]] <- cbind(meta, data.table(status = "ESTIMATED",
              nobs = nobs(fit), r_squared = unname(fixest::r2(fit, "r2")),
              within_r_squared = unname(fixest::r2(fit, "wr2")),
              dropped_terms = paste(fit$collin.var, collapse = "|"),
              elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs"))))
          saveRDS(list(coefficients = coef(fit), covariance = vcov(fit), formula = formula_text,
                       sample_key_sha256 = key_hash(sample), nobs = nobs(fit)),
                  file.path(output, "covariance", paste0(id, ".rds")))
        }
      }
      write_progress()
      message("Finished ", fuel, " / ", metric_value, " / ", group_name, ": ", model_counter, " fits")
    }
  }
  write_progress()
  jsonlite::write_json(list(design_sha256 = design_hash, code_sha256 = digest::digest(file = original, algo = "sha256"),
    preparation_sha256 = digest::digest(file = file.path(version, "diagnostics/preparation_manifest.json"), algo = "sha256"),
    mode = mode, intended_models = model_counter, created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    files = lapply(list.files(output, full.names = TRUE), function(p) {
      if (dir.exists(p)) return(NULL)
      list(file = basename(p), sha256 = digest::digest(file = p, algo = "sha256"))
    })), file.path(output, "run_manifest.json"), pretty = TRUE, auto_unbox = TRUE)
  writeLines(capture.output(sessionInfo()), file.path(output, "sessionInfo.txt"))
  invisible(output)
}


