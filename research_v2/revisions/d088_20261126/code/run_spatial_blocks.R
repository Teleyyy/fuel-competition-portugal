# Frozen D-078/D-079 predictive block decomposition.
# Run from the repository root with:
# source("research_v2/code/run_spatial_blocks.R")
# run_spatial_blocks()

run_spatial_blocks <- function(version = "research_v2") {
  required <- c("arrow", "data.table", "digest", "fixest", "ggplot2", "jsonlite")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Missing package(s): ", paste(missing, collapse = ", "))
  library(data.table)

  started <- Sys.time()
  expected_spec_hash <- "51c03f895d16a275f51cfb11771ff2a54fc2682aeb189e2abf0f50de4d2b55fb"
  spec_file <- file.path(version, "specification", "D_blocks_frozen.json")
  main_output <- file.path(version, "results", "spatial_prediction_v3_blocks")
  district_output <- file.path(version, "results", "spatial_prediction_v3_blocks_district")
  figure_dir <- file.path(version, "figures")
  figure_paths <- file.path(
    figure_dir,
    c(
      "D_rmse_ladder.pdf", "D_rmse_ladder.png",
      "D_shapley.pdf", "D_shapley.png",
      "D_shapley_district.pdf", "D_shapley_district.png"
    )
  )

  if (dir.exists(main_output) || dir.exists(district_output)) {
    stop("Final D-078 output directory already exists; use a new *_attemptN path for a failed/restarted run.")
  }
  if (any(file.exists(figure_paths))) {
    stop("At least one final D figure already exists; refusing to overwrite it.")
  }
  dir.create(main_output, recursive = TRUE)
  dir.create(district_output, recursive = TRUE)
  on.exit({
    if (!file.exists(file.path(main_output, "manifest.json"))) {
      fwrite(data.table(status = "FAILED_OR_INTERRUPTED", ended_utc = format(Sys.time(), tz = "UTC", usetz = TRUE)),
             file.path(main_output, "RUN_INCOMPLETE.csv"))
    }
  }, add = TRUE)

  spec_hash <- digest::digest(file = spec_file, algo = "sha256")
  if (!identical(spec_hash, expected_spec_hash)) {
    stop("Frozen D-block specification hash mismatch: ", spec_hash)
  }

  sha256 <- function(path) digest::digest(file = path, algo = "sha256")
  safe_write <- function(x, path) fwrite(x, path, na = "")
  fold_ci <- function(x) {
    n <- length(x)
    mean_x <- mean(x)
    se <- if (n > 1L) stats::sd(x) / sqrt(n) else NA_real_
    margin <- if (n > 1L) stats::qt(0.975, n - 1L) * se else NA_real_
    list(mean = mean_x, sd = stats::sd(x), se = se, low = mean_x - margin, high = mean_x + margin)
  }
  subset_label <- function(blocks) {
    if (!length(blocks)) return("FE only")
    paste(blocks, collapse = " + ")
  }
  make_id <- function(family, base_blocks, has_k = FALSE) {
    base_blocks <- c("R", "P", "A", "T")[c("R", "P", "A", "T") %chin% base_blocks]
    paste(c(if (has_k) family else "COMMON", base_blocks), collapse = "__")
  }
  all_base_sets <- unlist(
    lapply(0:4, function(k) combn(c("R", "P", "A", "T"), k, simplify = FALSE)),
    recursive = FALSE
  )
  all_base_sets[[1]] <- character()

  registry_path <- file.path(version, "results", "primary_execution_v1", "model_registry.csv")
  folds_path <- file.path(version, "results", "spatial_prediction_v2", "spatial_site_folds.csv")
  support_path <- file.path(version, "results", "spatial_prediction_v2", "scoring_support.csv")
  v2_scores_path <- file.path(version, "results", "spatial_prediction_v2", "fold_scores.csv")
  lookup_path <- file.path(version, "data", "municipality_district_lookup.csv")
  frame_dir <- file.path(version, "data", "model_frames")

  registry <- fread(registry_path)
  registry[, fuel_id := as.character(fuel_id)]
  specs <- registry[
    composition == "basic" & form == "raw" & (model_design == "bands" | radius_km == 2.5)
  ]
  if (nrow(specs) != 48L || any(specs$status != "ESTIMATED")) {
    stop("Expected 48 estimated D-076 primary specifications at circle 2.5 km or bands.")
  }
  setorder(specs, fuel_id, metric, model_design, step)
  folds <- fread(folds_path)
  if (anyDuplicated(folds$research_site_id) || !setequal(sort(unique(folds$fold)), 1:10)) {
    stop("Saved spatial-site folds are not a unique ten-fold assignment.")
  }
  support_ref <- fread(support_path)
  v2_ref <- fread(v2_scores_path)
  v2_ref[, fuel_id := as.character(fuel_id)]
  district_lookup <- fread(lookup_path)
  if (!all(c("municipality", "district") %chin% names(district_lookup))) {
    stop("District lookup must contain municipality and district.")
  }
  if (anyDuplicated(district_lookup$municipality)) stop("District lookup has duplicated municipalities.")

  # Derive the block term sets mechanically from adjacent frozen registry formulas.
  split_formula <- function(formula_text) {
    pieces <- strsplit(formula_text, "\\|", fixed = FALSE)[[1]]
    if (length(pieces) != 2L) stop("Unexpected registry formula: ", formula_text)
    rhs <- trimws(strsplit(trimws(pieces[1]), "~", fixed = TRUE)[[1]][2])
    rhs_terms <- if (identical(rhs, "1")) character() else strsplit(rhs, " \\+ ")[[1]]
    list(rhs = rhs_terms, fe = strsplit(trimws(pieces[2]), " \\+ ")[[1]])
  }
  cell_blocks <- function(cell_specs) {
    ordered <- cell_specs[match(paste0("S", 0:5), step)]
    if (anyNA(ordered$step)) stop("Missing S0-S5 specification in a D-076 cell.")
    parsed <- lapply(ordered$formula, split_formula)
    differences <- function(later, earlier) setdiff(later, earlier)
    blocks <- list(
      R = differences(parsed[[1]]$rhs, character()),
      P = differences(parsed[[2]]$rhs, parsed[[1]]$rhs),
      A = differences(parsed[[3]]$rhs, parsed[[2]]$rhs),
      T = differences(parsed[[4]]$rhs, parsed[[3]]$rhs),
      K_type = differences(parsed[[5]]$rhs, parsed[[4]]$rhs),
      K_brand = differences(parsed[[6]]$fe, parsed[[4]]$fe)
    )
    if (!identical(parsed[[1]]$fe, "municipality^year") ||
        !identical(parsed[[4]]$fe, "municipality^year") ||
        !identical(parsed[[6]]$fe, c("municipality^year", "brand_record_year"))) {
      stop("Unexpected fixed-effect structure in frozen registry cell.")
    }
    if (any(vapply(blocks[c("R", "P", "A", "T", "K_type", "K_brand")], length, integer(1)) == 0L)) {
      stop("At least one frozen D-block difference is empty.")
    }
    blocks
  }
  blocks_by_cell <- lapply(
    split(specs, by = c("fuel_id", "metric", "model_design"), keep.by = TRUE),
    cell_blocks
  )

  load_frames <- function(fuel) {
    result <- lapply(c("euclidean", "directed_road"), function(metric) {
      path <- file.path(frame_dir, paste0(fuel, "_", metric, ".parquet"))
      x <- as.data.table(arrow::read_parquet(path))
      x[, fuel_id := as.character(fuel_id)]
      for (name in c(
        "pop_ring_0_1km", "pop_ring_1_2_5km", "pop_ring_2_5_5km",
        "pop_ring_5_10km", "pop_ring_10_20km", "pop_ring_20_40km",
        "traffic_max_lv_adt_250m", "traffic_mean_lv_adt_2500m"
      )) x[, (paste0("l_", name)) := log1p(get(name))]
      x <- merge(x, folds[, .(research_site_id, fold)], by = "research_site_id", all.x = FALSE, sort = FALSE)
      x <- merge(x, district_lookup[, .(municipality, district)], by = "municipality", all.x = TRUE, sort = FALSE)
      if (anyNA(x$district)) stop("A model-frame municipality lacks a district lookup.")
      setorder(x, research_site_id, year, fuel_id)
      x[, key := paste(research_site_id, year, fuel_id, sep = "|")]
      x
    })
    names(result) <- c("euclidean", "directed_road")
    if (!identical(result[[1]]$key, result[[2]]$key)) stop("Metric frames do not share exact keys.")
    result
  }

  support_masks <- function(base, fold_value, district = FALSE) {
    train <- base[fold != fold_value]
    nominal <- base[fold == fold_value]
    if (!district) {
      training_geo <- unique(train[, .(municipality, year)])
      main <- nominal[training_geo, on = .(municipality, year), nomatch = 0L]
      main <- main[
        brand_record_year %chin% train$brand_record_year &
          type_l1_record_year %chin% train$type_l1_record_year
      ]
      return(list(train = train, nominal = nominal, MAIN = main))
    }
    training_geo <- unique(train[, .(district, year)])
    dist_full <- nominal[training_geo, on = .(district, year), nomatch = 0L]
    dist_full <- dist_full[
      brand_record_year %chin% train$brand_record_year &
        type_l1_record_year %chin% train$type_l1_record_year
    ]
    main_geo <- unique(train[, .(municipality, year)])
    main_subset <- nominal[main_geo, on = .(municipality, year), nomatch = 0L]
    main_subset <- main_subset[
      brand_record_year %chin% train$brand_record_year &
        type_l1_record_year %chin% train$type_l1_record_year
    ]
    list(train = train, nominal = nominal, DIST_FULL = dist_full, MAIN_SUBSET = main_subset)
  }

  score_fit <- function(formula_text, train, held, label, failures) {
    ssc <- fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, G.df = "min", t.df = "min")
    fit <- tryCatch(
      fixest::feols(
        as.formula(formula_text), train, vcov = ~municipality,
        ssc = ssc, fixef.rm = "none", notes = FALSE, warn = FALSE
      ),
      error = function(e) e
    )
    if (inherits(fit, "error")) {
      failures[[length(failures) + 1L]] <- cbind(label, error = conditionMessage(fit))
      return(list(fit = NULL, failures = failures))
    }
    if (nobs(fit) != nrow(train)) stop("fixest removed observations despite fixef.rm='none'.")
    dropped <- paste(fit$collin.var, collapse = "|")
    if (nzchar(dropped)) {
      failures[[length(failures) + 1L]] <- cbind(label, error = paste("Dropped term(s):", dropped))
      return(list(fit = NULL, failures = failures))
    }
    prediction <- tryCatch(predict(fit, newdata = held), error = function(e) e)
    if (inherits(prediction, "error")) {
      failures[[length(failures) + 1L]] <- cbind(label, error = paste("Prediction error:", conditionMessage(prediction)))
      return(list(fit = NULL, failures = failures))
    }
    if (length(prediction) != nrow(held) || anyNA(prediction)) stop("NA/unsupported prediction on frozen scoring mask.")
    list(fit = fit, prediction = prediction, failures = failures)
  }
  metric_record <- function(prediction, held, train, meta, mask) {
    error <- held$relative_price_cents - prediction
    train_mean <- mean(train$relative_price_cents)
    baseline_error <- held$relative_price_cents - train_mean
    cbind(
      meta,
      mask = mask,
      n_train = nrow(train),
      n_score = nrow(held),
      scoring_key_sha256 = digest::digest(paste(sort(held$key), collapse = "\n"), algo = "sha256", serialize = FALSE),
      squared_error = sum(error^2),
      rmse_cents = sqrt(mean(error^2)),
      sse_train_mean = sum(baseline_error^2),
      r2_oos_vs_train_mean = 1 - sum(error^2) / sum(baseline_error^2),
      r2_oos_vs_FE = NA_real_
    )
  }

  # Gate 1: exact re-execution of v2 FE/S0...S5 on every frozen fold-cell.
  gate_scores <- list(); gate_failures <- list(); gate_n <- 0L
  for (fuel in c("2101", "3201")) {
    frames <- load_frames(fuel)
    base <- frames$euclidean
    for (fold_value in 1:10) {
      masks <- support_masks(base, fold_value, district = FALSE)
      reference <- support_ref[fuel_id == fuel & fold == fold_value]
      if (nrow(reference) != 1L || nrow(masks$MAIN) != reference$common_scoring_rows ||
          digest::digest(paste(sort(masks$MAIN$key), collapse = "\n"), algo = "sha256", serialize = FALSE) != reference$scoring_key_sha256) {
        stop("Frozen v2 scoring-mask/key mismatch: ", fuel, "/", fold_value)
      }
      for (metric_value in names(frames)) for (design in c("circle", "bands")) {
        frame <- frames[[metric_value]]
        train <- frame[!key %chin% masks$nominal$key]
        held <- frame[match(masks$MAIN$key, key)]
        selected <- specs[fuel_id == fuel & metric == metric_value & model_design == design]
        selected <- rbindlist(list(
          data.table(step = "FE", formula = "relative_price_cents ~ 1 | municipality^year"),
          selected[, .(step, formula)]
        ))
        for (i in seq_len(nrow(selected))) {
          gate_n <- gate_n + 1L
          meta <- data.table(fuel_id = fuel, metric = metric_value, model_design = design, fold = fold_value, step = selected$step[i])
          scored <- score_fit(selected$formula[i], train, held, meta, gate_failures)
          gate_failures <- scored$failures
          if (is.null(scored$fit)) next
          record <- metric_record(scored$prediction, held, train, meta, "MAIN")
          record[, dropped_terms := ""]
          gate_scores[[length(gate_scores) + 1L]] <- record
        }
      }
    }
  }
  gate_scores_dt <- rbindlist(gate_scores, fill = TRUE)
  gate_failures_dt <- rbindlist(gate_failures, fill = TRUE)
  if (nrow(gate_failures_dt)) {
    safe_write(gate_failures_dt, file.path(main_output, "failures.csv"))
    stop("v2 replication gate encountered fitting/dropped-term failures.")
  }
  gate_compare <- merge(
    gate_scores_dt,
    v2_ref[, .(fuel_id, metric, model_design, fold, step, squared_error_v2 = squared_error, rmse_cents_v2 = rmse_cents)],
    by = c("fuel_id", "metric", "model_design", "fold", "step"), all = TRUE
  )
  gate_compare[, `:=`(
    abs_diff_squared_error = abs(squared_error - squared_error_v2),
    abs_diff_rmse_cents = abs(rmse_cents - rmse_cents_v2),
    rel_diff_squared_error = abs(squared_error - squared_error_v2) / pmax(abs(squared_error_v2), 1),
    rel_diff_rmse_cents = abs(rmse_cents - rmse_cents_v2) / pmax(abs(rmse_cents_v2), 1)
  )]
  gate_compare[, pass := !is.na(squared_error) & !is.na(squared_error_v2) &
                 rel_diff_squared_error <= 1e-9 & rel_diff_rmse_cents <= 1e-9]
  safe_write(gate_compare, file.path(main_output, "replication_gate.csv"))
  if (nrow(gate_compare) != 560L || !all(gate_compare$pass)) {
    stop("v2 replication gate failed; no block-decomposition results were produced.")
  }

  # 48 unique subsets (16 shared + 16 with type + 16 with brand), scored on main masks.
  run_decomposition <- function(district = FALSE) {
    all_scores <- list(); all_failures <- list(); fit_count <- 0L
    for (fuel in c("2101", "3201")) {
      frames <- load_frames(fuel)
      base <- frames$euclidean
      for (fold_value in 1:10) {
        masks <- support_masks(base, fold_value, district = district)
        score_masks <- if (district) c("DIST_FULL", "MAIN_SUBSET") else "MAIN"
        if (any(vapply(masks[score_masks], nrow, integer(1)) == 0L)) stop("Empty scoring mask.")
        for (metric in names(frames)) for (design in c("circle", "bands")) {
          frame <- frames[[metric]]
          train <- frame[!key %chin% masks$nominal$key]
          cell_key <- paste(fuel, metric, design, sep = ".")
          blocks <- blocks_by_cell[[cell_key]]
          for (base_set in all_base_sets) {
            variants <- list(
              list(family = "COMMON", has_k = FALSE),
              list(family = "TYPE", has_k = TRUE),
              list(family = "BRAND", has_k = TRUE)
            )
            for (variant in variants) {
              selected_blocks <- base_set
              if (variant$has_k) selected_blocks <- c(selected_blocks, if (variant$family == "TYPE") "K_type" else "K_brand")
              rhs_terms <- unlist(blocks[setdiff(selected_blocks, "K_brand")], use.names = FALSE)
              rhs <- if (length(rhs_terms)) paste(rhs_terms, collapse = " + ") else "1"
              fe_base <- if (district) "district^year" else "municipality^year"
              fe <- if ("K_brand" %chin% selected_blocks) paste(fe_base, "+ brand_record_year") else fe_base
              formula_text <- paste("relative_price_cents ~", rhs, "|", fe)
              subset_id <- make_id(variant$family, base_set, variant$has_k)
              meta <- data.table(
                fuel_id = fuel, metric = metric, model_design = design, fold = fold_value,
                subset_id = subset_id, subset_family = variant$family,
                selected_blocks = subset_label(selected_blocks), formula = formula_text
              )
              held_for_fit <- frame[match(masks[[score_masks[1]]]$key, key)]
              scored <- score_fit(formula_text, train, held_for_fit, meta, all_failures)
              all_failures <- scored$failures
              if (is.null(scored$fit)) next
              fit_count <- fit_count + 1L
              for (mask_name in score_masks) {
                held <- frame[match(masks[[mask_name]]$key, key)]
                prediction <- if (identical(mask_name, score_masks[1])) scored$prediction else predict(scored$fit, newdata = held)
                if (length(prediction) != nrow(held) || anyNA(prediction)) stop("NA prediction in decomposition.")
                all_scores[[length(all_scores) + 1L]] <- metric_record(prediction, held, train, meta, mask_name)
              }
            }
          }
        }
      }
    }
    list(scores = rbindlist(all_scores, fill = TRUE), failures = rbindlist(all_failures, fill = TRUE), fits = fit_count)
  }
  main_run <- run_decomposition(district = FALSE)
  if (nrow(main_run$failures)) {
    safe_write(main_run$failures, file.path(main_output, "failures.csv"))
    stop("Main decomposition encountered fitting/dropped-term failures.")
  }
  if (main_run$fits != 3840L) stop("Expected 3,840 main subset fits; got ", main_run$fits)

  add_fe_r2 <- function(scores) {
    fe <- scores[subset_id == "COMMON" & selected_blocks == "FE only", .(
      fuel_id, metric, model_design, fold, mask, fe_sse = squared_error
    )]
    scores <- merge(scores, fe, by = c("fuel_id", "metric", "model_design", "fold", "mask"), all.x = TRUE)
    if (anyNA(scores$fe_sse)) stop("Missing FE-only score for R2 calculation.")
    scores[, r2_oos_vs_FE := 1 - squared_error / fe_sse]
    scores[, fe_sse := NULL]
    scores
  }
  main_scores <- add_fe_r2(main_run$scores)

  make_shapley <- function(scores, masks) {
    families <- c("TYPE", "BRAND")
    rows <- list(); k <- 0L
    permutations <- factorial(0:4) * factorial(4:0) / factorial(5)
    for (family in families) {
      players <- c("R", "P", "A", "T", if (family == "TYPE") "K_type" else "K_brand")
      all_coalitions <- unlist(lapply(0:4, function(n) combn(players, n, simplify = FALSE)), recursive = FALSE)
      all_coalitions[[1]] <- character()
      cells <- unique(scores[, .(fuel_id, metric, model_design, fold, mask)])
      for (cell_index in seq_len(nrow(cells))) {
        cell <- cells[cell_index]
        cell_scores <- scores[
          fuel_id == cell$fuel_id & metric == cell$metric & model_design == cell$model_design &
            fold == cell$fold & mask == cell$mask
        ]
        get_rmse <- function(coalition) {
          has_k <- if (family == "TYPE") "K_type" %chin% coalition else "K_brand" %chin% coalition
          base_blocks <- coalition[coalition %chin% c("R", "P", "A", "T")]
          id <- make_id(family, base_blocks, has_k)
          found <- cell_scores[subset_id == id, rmse_cents]
          if (length(found) != 1L) stop("Missing Shapley coalition score: ", id)
          found
        }
        empty_rmse <- get_rmse(character())
        full_rmse <- get_rmse(players)
        phi <- numeric(length(players)); names(phi) <- players
        for (player in players) {
          total <- 0
          for (coalition in all_coalitions[!vapply(all_coalitions, function(x) player %chin% x, logical(1))]) {
            weight <- permutations[length(coalition) + 1L]
            total <- total + weight * ((empty_rmse - get_rmse(coalition)) - (empty_rmse - get_rmse(c(coalition, player))))
          }
          # The expression above is -marginal improvement, so change sign explicitly.
          phi[player] <- -total
        }
        efficiency_gap <- sum(phi) - (empty_rmse - full_rmse)
        if (abs(efficiency_gap) > 1e-10) stop("Shapley efficiency check failed: ", efficiency_gap)
        for (player in players) {
          without <- setdiff(players, player)
          k <- k + 1L
          rows[[k]] <- data.table(
            fuel_id = cell$fuel_id, metric = cell$metric, model_design = cell$model_design,
            fold = cell$fold, mask = cell$mask, set_family = family, block = player,
            shapley_cents = phi[player], full_improvement_cents = empty_rmse - full_rmse,
            leave_one_out_cents = get_rmse(without) - full_rmse,
            efficiency_gap = efficiency_gap
          )
        }
      }
    }
    rbindlist(rows)
  }
  summarise_shapley <- function(shapley) {
    shapley[, {
      stat <- fold_ci(shapley_cents)
      full <- mean(full_improvement_cents)
      list(
        shapley_cents = stat$mean, shapley_sd = stat$sd, shapley_se = stat$se,
        ci95_low = stat$low, ci95_high = stat$high,
        full_improvement_cents = full,
        percent_full_improvement = 100 * stat$mean / full,
        max_abs_efficiency_gap = max(abs(efficiency_gap))
      )
    }, by = .(fuel_id, metric, model_design, mask, set_family, block)]
  }
  ladder <- function(scores) {
    definitions <- data.table(
      series = c("FE", "S0", "S1", "S2", "S3", "S4 (type)", "S5 (brand)"),
      subset_id = c("COMMON", "COMMON__R", "COMMON__R__P", "COMMON__R__P__A", "COMMON__R__P__A__T", "TYPE__R__P__A__T", "BRAND__R__P__A__T")
    )
    base <- merge(scores, definitions, by = "subset_id", all = FALSE)
    base[, {
      rmse <- fold_ci(rmse_cents)
      list(
        mean_fold_rmse_cents = rmse$mean, rmse_fold_sd = rmse$sd, rmse_ci95_low = rmse$low,
        rmse_ci95_high = rmse$high, pooled_rmse_cents = sqrt(sum(squared_error) / sum(n_score)),
        n_scored = sum(n_score), folds = uniqueN(fold),
        r2_oos_vs_train_mean = 1 - sum(squared_error) / sum(sse_train_mean),
        r2_oos_vs_FE = if (series[1] == "FE") 0 else 1 - sum(squared_error) /
          sum(base[series == "FE" & fuel_id == .BY$fuel_id & metric == .BY$metric &
                   model_design == .BY$model_design & mask == .BY$mask, squared_error])
      )
    }, by = .(fuel_id, metric, model_design, mask, series)]
  }

  main_shapley_fold <- make_shapley(main_scores, "MAIN")
  main_shapley_summary <- summarise_shapley(main_shapley_fold)
  main_loo <- main_shapley_fold[, {
    stat <- fold_ci(leave_one_out_cents)
    list(mean_leave_one_out_cents = stat$mean, sd = stat$sd, se = stat$se, ci95_low = stat$low, ci95_high = stat$high)
  }, by = .(fuel_id, metric, model_design, mask, set_family, block)]
  main_ladder <- ladder(main_scores)

  # Required non-scored held-out rows: preserve all three overlapping flags and all 8 combinations.
  unsupported <- list(); u <- 0L
  for (fuel in c("2101", "3201")) {
    base <- load_frames(fuel)$euclidean
    for (fold_value in 1:10) {
      train <- base[fold != fold_value]; nominal <- base[fold == fold_value]
      nominal[, `:=`(
        M = !paste(municipality, year, sep = "|") %chin% paste(train$municipality, train$year, sep = "|"),
        B = !brand_record_year %chin% train$brand_record_year,
        T = !type_l1_record_year %chin% train$type_l1_record_year
      )]
      template <- CJ(M = c(FALSE, TRUE), B = c(FALSE, TRUE), T = c(FALSE, TRUE), unique = TRUE)
      counts <- nominal[, .N, by = .(M, B, T)]
      counts <- merge(template, counts, by = c("M", "B", "T"), all.x = TRUE)
      counts[is.na(N), N := 0L]
      u <- u + 1L
      unsupported[[u]] <- cbind(data.table(fuel_id = fuel, fold = fold_value), counts)
    }
  }
  unsupported_dt <- rbindlist(unsupported)

  # D-079 starts only after all main checks above have passed.
  district_run <- run_decomposition(district = TRUE)
  if (nrow(district_run$failures)) {
    safe_write(district_run$failures, file.path(district_output, "failures.csv"))
    stop("District decomposition encountered fitting/dropped-term failures.")
  }
  if (district_run$fits != 3840L) stop("Expected 3,840 district subset fits; got ", district_run$fits)
  district_scores <- add_fe_r2(district_run$scores)
  district_shapley_fold <- make_shapley(district_scores, c("DIST_FULL", "MAIN_SUBSET"))
  district_shapley_summary <- summarise_shapley(district_shapley_fold)
  district_loo <- district_shapley_fold[, {
    stat <- fold_ci(leave_one_out_cents)
    list(mean_leave_one_out_cents = stat$mean, sd = stat$sd, se = stat$se, ci95_low = stat$low, ci95_high = stat$high)
  }, by = .(fuel_id, metric, model_design, mask, set_family, block)]
  district_ladder <- ladder(district_scores)

  safe_write(main_scores, file.path(main_output, "fold_scores_subsets.csv"))
  safe_write(main_ladder, file.path(main_output, "ladder_summary.csv"))
  safe_write(main_shapley_fold, file.path(main_output, "shapley_fold.csv"))
  safe_write(main_shapley_summary, file.path(main_output, "shapley_summary.csv"))
  safe_write(main_loo, file.path(main_output, "leave_one_out.csv"))
  safe_write(unsupported_dt, file.path(main_output, "unsupported_breakdown.csv"))
  safe_write(data.table(), file.path(main_output, "failures.csv"))
  writeLines(character(), file.path(main_output, "warnings.txt"))
  safe_write(district_scores, file.path(district_output, "fold_scores_subsets.csv"))
  safe_write(district_ladder, file.path(district_output, "ladder_summary.csv"))
  safe_write(district_shapley_fold, file.path(district_output, "shapley_fold.csv"))
  safe_write(district_shapley_summary, file.path(district_output, "shapley_summary.csv"))
  safe_write(district_loo, file.path(district_output, "leave_one_out.csv"))
  safe_write(data.table(), file.path(district_output, "failures.csv"))
  writeLines(character(), file.path(district_output, "warnings.txt"))

  theme_d <- function() {
    ggplot2::theme_minimal(base_size = 9, base_family = "sans") +
      ggplot2::theme(
        panel.grid.minor = ggplot2::element_blank(),
        panel.grid.major.x = ggplot2::element_blank(),
        strip.text = ggplot2::element_text(face = "bold"),
        legend.position = "bottom",
        plot.title = ggplot2::element_text(face = "bold")
      )
  }
  fuel_names <- c("2101" = "Simple diesel", "3201" = "Simple gasoline 95")
  metric_names <- c("euclidean" = "Euclidean", "directed_road" = "Directed road")
  design_names <- c("circle" = "2.5 km circle", "bands" = "20 bands")
  plot_ladder <- copy(main_ladder)
  plot_ladder[, `:=`(
    fuel = factor(fuel_id, levels = names(fuel_names), labels = unname(fuel_names)),
    metric_design = factor(paste(metric, model_design), levels = c("euclidean circle", "euclidean bands", "directed_road circle", "directed_road bands"), labels = c("Euclidean / 2.5 km", "Euclidean / 20 bands", "Road / 2.5 km", "Road / 20 bands")),
    series = factor(series, levels = c("FE", "S0", "S1", "S2", "S3", "S4 (type)", "S5 (brand)"))
  )]
  p_ladder <- ggplot2::ggplot(plot_ladder, ggplot2::aes(series, mean_fold_rmse_cents, group = 1)) +
    ggplot2::geom_line(colour = "#17324D", linewidth = 0.45) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = rmse_ci95_low, ymax = rmse_ci95_high), width = 0.15, colour = "#8293A3") +
    ggplot2::geom_point(ggplot2::aes(shape = "Mean fold RMSE"), size = 1.8, colour = "#17324D") +
    ggplot2::geom_point(ggplot2::aes(y = pooled_rmse_cents, shape = "Pooled RMSE"), size = 1.8, colour = "#E69F00") +
    ggplot2::facet_grid(fuel ~ metric_design) +
    ggplot2::scale_shape_manual(values = c("Mean fold RMSE" = 16, "Pooled RMSE" = 17)) +
    ggplot2::labs(
      x = NULL, y = "RMSE (cents/litre)",
      title = "Spatial cross-validation RMSE ladder",
      subtitle = "Error bars: t intervals across ten folds; pooled RMSE is shown separately. Folds share training data."
    ) + theme_d() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
  ggplot2::ggsave(figure_paths[1], p_ladder, width = 8.27, height = 10.5, units = "in", device = grDevices::cairo_pdf)
  ggplot2::ggsave(figure_paths[2], p_ladder, width = 8.27, height = 10.5, units = "in", dpi = 300)

  make_shapley_plot <- function(summary_dt, title) {
    plot_dt <- copy(summary_dt)
    plot_dt[, `:=`(
      fuel = factor(fuel_id, levels = names(fuel_names), labels = unname(fuel_names)),
      metric_design = factor(paste(metric, model_design), levels = c("euclidean circle", "euclidean bands", "directed_road circle", "directed_road bands"), labels = c("Euclidean / 2.5 km", "Euclidean / 20 bands", "Road / 2.5 km", "Road / 20 bands")),
      set_family = factor(set_family, levels = c("TYPE", "BRAND"), labels = c("Type set", "Brand set")),
      block = factor(block, levels = c("R", "P", "A", "T", "K_type", "K_brand"), labels = c("Rivals", "Population", "Access", "Traffic", "Type", "Brand"))
    )]
    ggplot2::ggplot(plot_dt, ggplot2::aes(shapley_cents, block)) +
      ggplot2::geom_vline(xintercept = 0, colour = "#8293A3", linewidth = 0.35) +
      ggplot2::geom_errorbarh(ggplot2::aes(xmin = ci95_low, xmax = ci95_high), height = 0.18, colour = "#8293A3") +
      ggplot2::geom_point(colour = "#0072B2", size = 1.5) +
      ggplot2::facet_grid(set_family + fuel ~ metric_design, scales = "free_y", space = "free_y") +
      ggplot2::labs(
        x = "Shapley contribution to mean-fold RMSE improvement (cents/litre)", y = NULL,
        title = title,
        subtitle = "Intervals describe validation variability across folds; folds share training data and are not independent samples."
      ) + theme_d()
  }
  p_shapley <- make_shapley_plot(main_shapley_summary, "Predictive contributions beyond municipality-year fixed effects")
  ggplot2::ggsave(figure_paths[3], p_shapley, width = 8.27, height = 11.4, units = "in", device = grDevices::cairo_pdf)
  ggplot2::ggsave(figure_paths[4], p_shapley, width = 8.27, height = 11.4, units = "in", dpi = 300)
  p_district <- make_shapley_plot(district_shapley_summary, "Predictive contributions beyond district-year fixed effects") +
    ggplot2::facet_grid(mask + set_family + fuel ~ metric_design, scales = "free_y", space = "free_y")
  ggplot2::ggsave(figure_paths[5], p_district, width = 8.27, height = 15.5, units = "in", device = grDevices::cairo_pdf)
  ggplot2::ggsave(figure_paths[6], p_district, width = 8.27, height = 15.5, units = "in", dpi = 300)

  input_paths <- c(
    spec_file, registry_path, folds_path, support_path, v2_scores_path, lookup_path,
    unlist(lapply(c("2101", "3201"), function(fuel) file.path(frame_dir, paste0(fuel, c("_euclidean.parquet", "_directed_road.parquet")))))
  )
  output_paths <- c(
    list.files(main_output, full.names = TRUE), list.files(district_output, full.names = TRUE), figure_paths
  )
  manifest <- list(
    status = "COMPLETE",
    task = "D-078/D-079 frozen spatial predictive block decomposition",
    spec_sha256 = spec_hash,
    code_sha256 = sha256(file.path(version, "code", "run_spatial_blocks.R")),
    inputs_sha256 = as.list(stats::setNames(vapply(input_paths, sha256, character(1)), input_paths)),
    outputs_sha256 = as.list(stats::setNames(vapply(output_paths, sha256, character(1)), output_paths)),
    package_versions = as.list(vapply(required, function(pkg) as.character(utils::packageVersion(pkg)), character(1))),
    replication_gate = list(cells = nrow(gate_compare), max_relative_rmse_difference = max(gate_compare$rel_diff_rmse_cents), max_relative_squared_error_difference = max(gate_compare$rel_diff_squared_error)),
    main_fits = main_run$fits,
    district_fits = district_run$fits,
    elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
    created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE)
  )
  jsonlite::write_json(manifest, file.path(main_output, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
  jsonlite::write_json(manifest, file.path(district_output, "manifest.json"), pretty = TRUE, auto_unbox = TRUE)
  invisible(list(main = main_output, district = district_output, figures = figure_paths, manifest = manifest))
}
