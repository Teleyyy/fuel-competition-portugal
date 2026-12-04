# Post-estimation export QA for the D-078/D-079 block-decomposition figures.
# Run after run_spatial_blocks.R from the repository root.

export_spatial_blocks_figures <- function(version = "research_v2") {
  stopifnot(requireNamespace("data.table", quietly = TRUE), requireNamespace("ggplot2", quietly = TRUE),
            requireNamespace("digest", quietly = TRUE), requireNamespace("jsonlite", quietly = TRUE))
  library(data.table)
  main_dir <- file.path(version, "results", "spatial_prediction_v3_blocks")
  district_dir <- file.path(version, "results", "spatial_prediction_v3_blocks_district")
  figure_dir <- file.path(version, "figures")
  main_ladder <- fread(file.path(main_dir, "ladder_summary.csv"))
  main_shapley <- fread(file.path(main_dir, "shapley_summary.csv"))
  district_shapley <- fread(file.path(district_dir, "shapley_summary.csv"))
  figure_paths <- file.path(figure_dir, c(
    "D_rmse_ladder.pdf", "D_rmse_ladder.png", "D_shapley.pdf", "D_shapley.png",
    "D_shapley_district.pdf", "D_shapley_district.png"
  ))
  if (!all(file.exists(figure_paths))) stop("Expected initial D figure exports are absent.")
  theme_d <- function() {
    ggplot2::theme_minimal(base_size = 9, base_family = "sans") +
      ggplot2::theme(
        panel.grid.minor = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank(),
        strip.text = ggplot2::element_text(face = "bold"), legend.position = "bottom",
        plot.title = ggplot2::element_text(face = "bold"),
        panel.background = ggplot2::element_rect(fill = "white", colour = NA),
        plot.background = ggplot2::element_rect(fill = "white", colour = NA)
      )
  }
  fuel_names <- c("2101" = "Simple diesel", "3201" = "Simple gasoline 95")
  format_ladder <- copy(main_ladder)
  format_ladder[, `:=`(
    fuel = factor(fuel_id, levels = names(fuel_names), labels = unname(fuel_names)),
    metric_design = factor(paste(metric, model_design),
      levels = c("euclidean circle", "euclidean bands", "directed_road circle", "directed_road bands"),
      labels = c("Euclidean / 2.5 km", "Euclidean / 20 bands", "Road / 2.5 km", "Road / 20 bands")),
    series = factor(series, levels = c("FE", "S0", "S1", "S2", "S3", "S4 (type)", "S5 (brand)"))
  )]
  p_ladder <- ggplot2::ggplot(format_ladder, ggplot2::aes(series, mean_fold_rmse_cents, group = 1)) +
    ggplot2::geom_line(colour = "#17324D", linewidth = 0.45) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = rmse_ci95_low, ymax = rmse_ci95_high), width = 0.15, colour = "#8293A3") +
    ggplot2::geom_point(ggplot2::aes(shape = "Mean fold RMSE"), size = 1.8, colour = "#17324D") +
    ggplot2::geom_point(ggplot2::aes(y = pooled_rmse_cents, shape = "Pooled RMSE"), size = 1.8, colour = "#E69F00") +
    ggplot2::facet_grid(fuel ~ metric_design) +
    ggplot2::scale_shape_manual(values = c("Mean fold RMSE" = 16, "Pooled RMSE" = 17)) +
    ggplot2::labs(x = NULL, y = "RMSE (cents/litre)", title = "Spatial cross-validation RMSE ladder",
      subtitle = "Error bars: t intervals across ten folds; pooled RMSE is shown separately. Folds share training data.") +
    theme_d() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
  make_shapley <- function(summary_dt, title, include_mask = FALSE) {
    d <- copy(summary_dt)
    d[, `:=`(
      fuel = factor(fuel_id, levels = names(fuel_names), labels = unname(fuel_names)),
      metric_design = factor(paste(metric, model_design),
        levels = c("euclidean circle", "euclidean bands", "directed_road circle", "directed_road bands"),
        labels = c("Euclidean / 2.5 km", "Euclidean / 20 bands", "Road / 2.5 km", "Road / 20 bands")),
      set_family = factor(set_family, levels = c("TYPE", "BRAND"), labels = c("Type set", "Brand set")),
      block = factor(block, levels = c("R", "P", "A", "T", "K_type", "K_brand"),
        labels = c("Rivals", "Population", "Access", "Traffic", "Type", "Brand"))
    )]
    p <- ggplot2::ggplot(d, ggplot2::aes(shapley_cents, block)) +
      ggplot2::geom_vline(xintercept = 0, colour = "#8293A3", linewidth = 0.35) +
      ggplot2::geom_errorbarh(ggplot2::aes(xmin = ci95_low, xmax = ci95_high), height = 0.18, colour = "#8293A3") +
      ggplot2::geom_point(colour = "#0072B2", size = 1.5) +
      ggplot2::labs(x = "Shapley contribution to mean-fold RMSE improvement (cents/litre)", y = NULL,
        title = title, subtitle = "Intervals describe validation variability across folds; folds share training data and are not independent samples.") + theme_d()
    if (include_mask) p + ggplot2::facet_grid(mask + set_family + fuel ~ metric_design, scales = "free_y", space = "free_y")
    else p + ggplot2::facet_grid(set_family + fuel ~ metric_design, scales = "free_y", space = "free_y")
  }
  p_shapley <- make_shapley(main_shapley, "Predictive contributions beyond municipality-year fixed effects")
  p_district <- make_shapley(district_shapley, "Predictive contributions beyond district-year fixed effects", include_mask = TRUE)
  ggplot2::ggsave(figure_paths[1], p_ladder, width = 8.27, height = 10.5, units = "in", device = grDevices::cairo_pdf, bg = "white")
  ggplot2::ggsave(figure_paths[2], p_ladder, width = 8.27, height = 10.5, units = "in", dpi = 300, bg = "white")
  ggplot2::ggsave(figure_paths[3], p_shapley, width = 8.27, height = 11.4, units = "in", device = grDevices::cairo_pdf, bg = "white")
  ggplot2::ggsave(figure_paths[4], p_shapley, width = 8.27, height = 11.4, units = "in", dpi = 300, bg = "white")
  ggplot2::ggsave(figure_paths[5], p_district, width = 8.27, height = 15.5, units = "in", device = grDevices::cairo_pdf, bg = "white")
  ggplot2::ggsave(figure_paths[6], p_district, width = 8.27, height = 15.5, units = "in", dpi = 300, bg = "white")
  exporter <- file.path(version, "code", "export_spatial_blocks_figures.R")
  output_files <- c(
    list.files(main_dir, full.names = TRUE)[basename(list.files(main_dir, full.names = TRUE)) != "manifest.json"],
    list.files(district_dir, full.names = TRUE)[basename(list.files(district_dir, full.names = TRUE)) != "manifest.json"],
    figure_paths
  )
  output_hashes <- as.list(stats::setNames(vapply(output_files, function(path) digest::digest(file = path, algo = "sha256"), character(1)), output_files))
  for (manifest_path in c(file.path(main_dir, "manifest.json"), file.path(district_dir, "manifest.json"))) {
    manifest <- jsonlite::read_json(manifest_path, simplifyVector = TRUE)
    manifest$outputs_sha256 <- output_hashes
    manifest$figure_export_code_sha256 <- digest::digest(file = exporter, algo = "sha256")
    manifest$figure_export_note <- "Initial transparent-background D figures were re-exported with an explicit white paper background; numerical inputs and results were unchanged."
    jsonlite::write_json(manifest, manifest_path, pretty = TRUE, auto_unbox = TRUE)
  }
  invisible(figure_paths)
}
