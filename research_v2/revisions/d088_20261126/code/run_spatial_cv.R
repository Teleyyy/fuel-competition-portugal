# D-076 paired spatial validation; uses saved model frames and formulas.
run_unified_cv <- function(version = "research_v2", model_run = "primary_execution_v1",
                           output_name = "spatial_prediction_v1", smoke = FALSE) {
  for (p in c("arrow", "data.table", "fixest", "digest", "jsonlite"))
    if (!requireNamespace(p, quietly = TRUE)) stop("Missing package: ", p)
  library(data.table)
  output <- file.path(version, "results", output_name)
  if (dir.exists(output)) stop("Output exists, choose a new output_name.")
  dir.create(output, recursive = TRUE)
  frame_dir <- file.path(version, "data/model_frames")
  registry <- fread(file.path(version, "results", model_run, "model_registry.csv"))
  registry[, fuel_id := as.character(fuel_id)]
  specs <- registry[composition == "basic" & form == "raw" &
                    (model_design == "bands" | radius_km == 2.5)]
  if (nrow(specs) != 48L || any(specs$status != "ESTIMATED")) stop("Expected all 48 primary raw-count specifications.")
  all <- as.data.table(arrow::read_parquet(file.path(version, "data/annual_common_sample.parquet")))
  sites <- unique(all[, .(research_site_id, pttm06_e, pttm06_n)])
  stopifnot(!anyDuplicated(sites$research_site_id))
  sites[, cell := paste(floor(pttm06_e / 20000), floor(pttm06_n / 20000), sep = "_")]
  cells <- sort(unique(sites$cell))
  set.seed(20261117L)
  cell_folds <- data.table(cell = sample(cells), fold = rep(1:10, length.out = length(cells)))
  sites <- merge(sites, cell_folds, by = "cell", sort = FALSE)
  fwrite(sites, file.path(output, "spatial_site_folds.csv"))
  population <- paste0("pop_ring_", c("0_1", "1_2_5", "2_5_5", "5_10", "10_20", "20_40"), "km")
  traffic <- c("traffic_max_lv_adt_250m", "traffic_mean_lv_adt_2500m")
  ssc <- fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
  scores <- list(); support <- list(); failures <- list(); n <- 0L
  for (fuel in if (smoke) "2101" else c("2101", "3201")) {
    frames <- lapply(c("euclidean", "directed_road"), function(metric) {
      x <- as.data.table(arrow::read_parquet(file.path(frame_dir, paste0(fuel, "_", metric, ".parquet"))))
      x[, fuel_id := as.character(fuel_id)]
      for (name in c(population, traffic)) x[, (paste0("l_", name)) := log1p(get(name))]
      x <- merge(x, sites[, .(research_site_id, fold)], by = "research_site_id", sort = FALSE)
      setorder(x, research_site_id, year, fuel_id)
      x[, key := paste(research_site_id, year, fuel_id, sep = "|")]
      x
    })
    names(frames) <- c("euclidean", "directed_road")
    stopifnot(identical(frames[[1]]$key, frames[[2]]$key))
    base <- frames[[1]]
    for (fold_value in if (smoke) 1:2 else 1:10) {
      train_base <- base[fold != fold_value]
      candidate <- base[fold == fold_value]
      # Explicitly use the same supported test rows for every specification.
      train_cells <- unique(train_base[, .(municipality, year)])
      test <- candidate[train_cells, on = .(municipality, year), nomatch = 0L]
      test <- test[brand_record_year %chin% train_base$brand_record_year &
                   type_l1_record_year %chin% train_base$type_l1_record_year]
      if (!nrow(test)) stop("Empty common scoring fold: ", fuel, "/", fold_value)
      score_key <- digest::digest(paste(sort(test$key), collapse = "\n"), algo = "sha256", serialize = FALSE)
      support[[length(support) + 1L]] <- data.table(fuel_id = fuel, fold = fold_value,
          nominal_holdout_rows = nrow(candidate), common_scoring_rows = nrow(test), scoring_key_sha256 = score_key)
      for (metric_value in names(frames)) for (design in c("circle", "bands")) {
        frame <- frames[[metric_value]]
        train <- frame[!key %chin% candidate$key]
        held <- frame[match(test$key, key)]
        chosen <- specs[fuel_id == fuel & metric == metric_value & model_design == design]
        chosen <- rbindlist(list(data.table(step = "FE", formula = "relative_price_cents ~ 1 | municipality^year"),
                                chosen[, .(step, formula)]))
        for (i in seq_len(nrow(chosen))) {
          n <- n + 1L
          formula <- chosen$formula[i]
          fit <- tryCatch(fixest::feols(as.formula(formula), train, vcov = ~municipality,
                                      ssc = ssc, fixef.rm = "none", notes = FALSE, warn = FALSE), error = function(e) e)
          if (inherits(fit, "error")) {
            failures[[length(failures) + 1L]] <- data.table(fuel_id = fuel, metric = metric_value, model_design = design, fold = fold_value,
                                                       step = chosen$step[i], error = conditionMessage(fit))
            next
          }
          stopifnot(nobs(fit) == nrow(train))
          prediction <- predict(fit, newdata = held)
          if (length(prediction) != nrow(held) || anyNA(prediction)) stop("Unsupported predictions despite common scoring mask")
          error <- held$relative_price_cents - prediction
          scores[[n]] <- data.table(fuel_id = fuel, metric = metric_value, model_design = design, fold = fold_value,
              step = chosen$step[i], n_train = nrow(train), n_score = nrow(held),
              scoring_key_sha256 = score_key, squared_error = sum(error^2), rmse_cents = sqrt(mean(error^2)),
              dropped_terms = paste(fit$collin.var, collapse = "|"))
        }
      }
      fwrite(rbindlist(scores, fill = TRUE), file.path(output, "fold_scores.csv"))
      message("CV fuel ", fuel, ", fold ", fold_value, " complete")
    }
  }
  score <- rbindlist(scores, fill = TRUE)
  fwrite(rbindlist(support), file.path(output, "scoring_support.csv"))
  fwrite(rbindlist(failures, fill = TRUE), file.path(output, "failures.csv"))
  summary <- score[, .(pooled_rmse_cents = sqrt(sum(squared_error) / sum(n_score)),
                        mean_fold_rmse_cents = mean(rmse_cents), n_scored = sum(n_score),
                        folds = uniqueN(fold)), by = .(fuel_id, metric, model_design, step)]
  fwrite(summary, file.path(output, "prediction_summary.csv"))
  order <- c("FE", paste0("S", 0:5))
  score[, step_order := match(step, order)]
  setorder(score, fuel_id, metric, model_design, fold, step_order)
  score[, paired_improvement := shift(rmse_cents) - rmse_cents,
        by = .(fuel_id, metric, model_design, fold)]
  paired <- score[!is.na(paired_improvement), .(mean_improvement_cents = mean(paired_improvement),
        se = sd(paired_improvement) / sqrt(.N), folds = .N),
        by = .(fuel_id, metric, model_design, step)]
  paired[, ci95_low := mean_improvement_cents - qt(.975, folds-1) * se]
  paired[, ci95_high := mean_improvement_cents + qt(.975, folds-1) * se]
  fwrite(paired, file.path(output, "paired_block_improvements.csv"))
  road <- dcast(score, fuel_id + model_design + fold + step ~ metric, value.var = "rmse_cents")
  road[, road_improvement_cents := euclidean - directed_road]
  contrasts <- road[, .(mean_improvement_cents = mean(road_improvement_cents),
                       se = sd(road_improvement_cents) / sqrt(.N), folds = .N),
                   by = .(fuel_id, model_design, step)]
  contrasts[, ci95_low := mean_improvement_cents - qt(.975, folds-1) * se]
  contrasts[, ci95_high := mean_improvement_cents + qt(.975, folds-1) * se]
  fwrite(contrasts, file.path(output, "paired_road_comparison.csv"))
  jsonlite::write_json(list(code_sha256 = digest::digest(file=file.path(version,"code/run_spatial_cv.R"),algo="sha256"),
    design_sha256 = digest::digest(file=file.path(version,"specification/design_D076_frozen.json"),algo="sha256"),
    seed=20261117, smoke=smoke, fold_intervals="Pointwise t intervals across 10 fold contrasts; descriptive CV uncertainty, folds share training data.",
    created_utc = format(Sys.time(),tz="UTC",usetz=TRUE)), file.path(output,"manifest.json"),pretty=TRUE,auto_unbox=TRUE)
  invisible(output)
}



