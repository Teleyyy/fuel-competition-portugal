# Part B figures, D-078. Run from the repository root:
# Rscript research_v2/code/plot_part_B.R
# Only saved summaries are plotted. No estimation or source-price processing.
# Municipality medians, point-in-polygon allocation and plotting quantiles are the
# presentation aggregations explicitly requested in POSITRON_PROMPT_B_FIGURES.txt.
# Existing exports are never overwritten. No network services are used.

run_part_B_figures <- function(out = "research_v2/figures") {
  packages <- c("ggplot2", "dplyr", "tidyr", "sf", "gridExtra", "gtable",
                "jsonlite", "digest", "scales", "ragg")
  stopifnot(all(vapply(packages, requireNamespace, logical(1), quietly = TRUE)))
  suppressPackageStartupMessages({
    library(ggplot2); library(dplyr); library(tidyr); library(sf)
  })
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  res <- "research_v2/results/part_B_v1"
  code <- "research_v2/code/plot_part_B.R"
  theme_file <- ".agents/skills/r-scientific-visualisation/assets/r_visualisation_theme.R"
  spec <- c("research_v2/specification/part_B_frozen.json",
            "research_v2/specification/part_B_amendment_1.json")
  expected_spec <- c("291c05b6a240ae7189e2885314a1708cd06e3487053f39ef94b189d49c2d4d42",
                     "ab8f8472be154ac324eb52a0cf175439c3bbd493f0dc779a24ee18bab620f891")
  sha <- function(p) digest::digest(file = p, algo = "sha256")
  stopifnot(identical(unname(vapply(spec, sha, character(1))), expected_spec))
  names_base <- c("B1_synchronisation", "B1a_synchronisation_constant_panel", "B2_brand_sync",
                  "B3_decomposition", "B4_persistence", "B5_group_prices", "B5a_group_price_levels",
                  "B6_map_diesel_brand", "B7_map_diesel_national", "B8_map_diesel_municipality",
                  "B6_map_gasoline_brand", "B7_map_gasoline_national",
                  "B8_map_gasoline_municipality")
  targets <- c(as.vector(outer(names_base, c(".pdf", ".png"), paste0)), "B_figures_manifest.json")
  stopifnot(!any(file.exists(file.path(out, targets))))
  csv_names <- c("sync_size_yearly_main", "sync_size_yearly_constant_panel", "sync_yearly_main",
                 "decomposition_by_year", "persistence_rank_correlation", "persistence_quintile_transitions",
                 "weekly_series", "coverage_by_year", "site_persistent_levels")
  csv_paths <- file.path(res, paste0(csv_names, ".csv"))
  gpkg <- "data/external/caop2025/extracted/Continente_CAOP2025.gpkg"
  provenance_paths <- file.path(res, c("manifest_analysis.json", "manifest_decomposition.json"))
  inputs <- c(spec, csv_paths, gpkg, provenance_paths, theme_file,
              "research_v2/POSITRON_PROMPT_B_FIGURES.txt")
  input_hashes <- setNames(vapply(inputs, sha, character(1)), inputs)
  a_manifest <- jsonlite::read_json(provenance_paths[1], simplifyVector = TRUE)
  d_manifest <- jsonlite::read_json(provenance_paths[2], simplifyVector = TRUE)
  upstream <- unlist(c(a_manifest$outputs, a_manifest$amendment_1$outputs,
                setNames(d_manifest$output_sha256, "decomposition_by_year.csv")), use.names = TRUE)
  upstream_checks <- lapply(csv_paths, function(p) {
    expected <- unname(upstream[basename(p)])
    actual <- sha(p)
    stopifnot(length(expected) == 1L, !is.na(expected), identical(expected, actual))
    list(path = p, expected_sha256 = expected, actual_sha256 = actual, pass = TRUE)
  })
  stopifnot(a_manifest$spec_sha256 == expected_spec[1], d_manifest$spec_sha256 == expected_spec[1],
            a_manifest$amendment_1$spec_sha256 == expected_spec[2])
  dat <- setNames(lapply(csv_paths, read.csv, stringsAsFactors = FALSE, check.names = FALSE), csv_names)
  source(theme_file, local = TRUE)
  # Explicit generic fallback is supported by both Cairo and ragg; no unverified font.
  options(viz.font_family = "sans")
  theme_set(theme_research("paper", base_size = 10, base_family = "sans") +
              theme(plot.title = element_text(size = 11), legend.text = element_text(size = 8),
                    legend.title = element_text(size = 8), axis.text = element_text(size = 8),
                    plot.margin = margin(6, 7, 6, 7)))
  fuel_labels <- c(`2101` = "Simple diesel", `3201` = "Gasoline 95")
  fuels <- function(x) factor(x, levels = c(2101, 3201), labels = fuel_labels)
  year_scale <- function() scale_x_continuous(breaks = 2019:2026,
                                              labels = c(as.character(2019:2025), "2026*"))
  scope_labels <- c(within_brand_national = "Same brand, national",
                    within_brand_district = "Same brand, district",
                    cross_brand_district = "Different brands, district")
  scope_cols <- c("Same brand, national" = "#17324D", "Same brand, district" = "#0072B2",
                  "Different brands, district" = "#E69F00")
  group_cols <- c("Oil major" = "#17324D", "Supermarket" = "#0072B2", "Other" = "#E69F00")
  measure_cols <- c("Relative to national week" = "#17324D", "Relative to brand-week" = "#0072B2")
  measure_labels <- c(r1_vs_national_week = "Relative to national week", r2_vs_brand_week = "Relative to brand-week")
  base_note <- paste("Source: DGEG working_v2; saved Part B summaries. Tuesday prices, fresh within two days.",
                     "Unweighted sites, not sales. Record-year brands are proxies, not verified pricing authorities.")
  amendment_note <- paste("POST-RESULT AMENDMENT 1: identical change size added after inspecting direction agreement.",
                         "Mover pairs only; changes on the 0.1 c/l grid. Brand-district cells require at least three movers.")
  # grid layout keeps all figures upright at exactly 210 mm width; no external compositor.
  wrap <- function(x, width = 111) paste(strwrap(x, width = width), collapse = "\n")
  text_grob <- function(x, size, bold = FALSE, color = "#22313F") {
    grid::textGrob(x, x = 0, y = 1, hjust = 0, vjust = 1,
                   gp = grid::gpar(fontfamily = "sans", fontsize = size,
                                   fontface = if (bold) "bold" else "plain", col = color))
  }
  pages <- list(); output_meta <- list(); spotchecks <- list()
  page <- function(name, title, subtitle, body, caption, height = 245) {
    top <- gridExtra::arrangeGrob(text_grob(title, 15, TRUE, "#17324D"),
                                 text_grob(wrap(subtitle, 107), 9.3),
                                 ncol = 1, heights = grid::unit(c(8, 13), "mm"))
    foot <- wrap(paste(caption, base_note), 118)
    fh <- 3.3 * length(strsplit(foot, "\n", fixed = TRUE)[[1]]) + 3
    inner <- gridExtra::arrangeGrob(top, body, text_grob(foot, 7.8, color = "#526471"),
                                    ncol = 1, heights = grid::unit.c(grid::unit(22, "mm"),
                                      grid::unit(1, "null"), grid::unit(fh, "mm")))
    full <- grid::grobTree(inner, vp = grid::viewport(width = grid::unit(196, "mm"),
                                                    height = grid::unit(height - 14, "mm")))
    for (ext in c("pdf", "png")) {
      p <- file.path(out, paste0(name, ".", ext))
      if (ext == "pdf") grDevices::cairo_pdf(p, width = 210/25.4, height = height/25.4,
                                             family = "sans", onefile = TRUE)
      else ragg::agg_png(p, width = 210, height = height, units = "mm", res = 300, background = "white")
      grid::grid.newpage(); grid::grid.draw(full); grDevices::dev.off()
      output_meta[[length(output_meta) + 1L]] <<- list(path = p, sha256 = sha(p),
        bytes = unname(file.info(p)$size), width_mm = 210, height_mm = height,
        dpi = if (ext == "png") 300 else NULL, page_count = 1, visual_review = "pending")
    }
    pages[[name]] <<- full
    message("Created ", name)
  }
  check <- function(fig, input, key, column, expected, plotted, tolerance = 1e-10) {
    stopifnot(length(expected) == 1L, length(plotted) == 1L, is.finite(expected), is.finite(plotted),
              abs(expected - plotted) <= tolerance)
    spotchecks[[length(spotchecks) + 1L]] <<- list(figure = fig, source = file.path(res, input),
       source_key = key, column = column, expected = expected, plotted = plotted,
       absolute_difference = abs(expected - plotted), tolerance = tolerance, pass = TRUE)
  }
  for (which_panel in c("main", "constant")) {
    csv <- if (which_panel == "main") "sync_size_yearly_main" else "sync_size_yearly_constant_panel"
    s <- dat[[csv]] |> filter(scope %in% names(scope_labels), brand %in% c("ALL", "ALL_SUPPORTED_BRANDS")) |>
      mutate(fuel = fuels(fuel_id), comparison = factor(scope_labels[scope], levels = unname(scope_labels)))
    stopifnot(nrow(s) == 48L, all(s$status == "POST_RESULT_AMENDMENT_1"))
    p <- ggplot(s, aes(year, E_equal_size, color = comparison, linetype = comparison, shape = comparison)) +
      geom_line(linewidth = .7) + geom_point(size = 2) +
      facet_wrap(~fuel, nrow = 1) + year_scale() +
      scale_y_continuous("Share of mover pairs with identical change size", limits = c(0, 1),
                         breaks = seq(0, 1, .2), labels = scales::label_percent(accuracy = 1)) +
      scale_colour_manual(values = scope_cols, name = NULL) +
      scale_linetype_manual(values = c("solid", "dashed", "dotdash"), name = NULL) +
      scale_shape_manual(values = c(16, 17, 15), name = NULL) + labs(x = NULL) +
      guides(colour = guide_legend(ncol = 1), linetype = guide_legend(ncol = 1), shape = guide_legend(ncol = 1)) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.key.width = grid::unit(13, "mm"))
    nm <- if (which_panel == "main") "B1_synchronisation" else "B1a_synchronisation_constant_panel"
    page(nm, if (which_panel == "main") "B1  Common changes across the country" else "B1a  Common changes: constant panel",
         if (which_panel == "main") "Identical weekly price changes, 2019–2026*" else
           "Fixed 2019–2025 composition and unchanged brand identity; 2026* uses these sites where eligible",
         ggplotGrob(p), paste(amendment_note, "*2026 is partial, through July. Pair-weighted over supported weeks.",
                             "Synchronisation is compatible with, but does not establish, central price setting."), 225)
    src <- dat[[csv]] |> filter(fuel_id == 2101, year == 2025, scope == "within_brand_national", brand == "ALL_SUPPORTED_BRANDS")
    built <- ggplot_build(p)$data[[2]]
    obs <- built$y[built$PANEL == 1 & built$x == 2025 & built$group == 1]
    check(nm, paste0(csv, ".csv"), "2101 / 2025 / within_brand_national / ALL_SUPPORTED_BRANDS", "E_equal_size", src$E_equal_size, obs)
  }
  # All supported brands in either endpoint year; alphabetical, not outcome-ranked.
  bs <- dat$sync_size_yearly_main |> filter(fuel_id == 2101, scope == "within_brand_national",
                  !brand %in% c("ALL", "ALL_SUPPORTED_BRANDS"), year %in% c(2019, 2025))
  brand_order <- sort(unique(bs$brand))
  bs <- tidyr::expand_grid(brand = brand_order, year = c(2019L, 2025L)) |>
    left_join(bs, by = c("brand", "year")) |>
    mutate(brand = factor(brand, levels = rev(brand_order)), endpoint = factor(year))
  pretty_brand <- function(x) {
    z <- tools::toTitleCase(x); z[x == "bp"] <- "BP"; z[x == "intermarche"] <- "Intermarché"; z
  }
  pb <- ggplot(bs, aes(E_equal_size, brand, color = endpoint, shape = endpoint)) +
    geom_point(size = 3, na.rm = TRUE, position = position_dodge(width = .48)) +
    geom_text(data = filter(bs, is.na(E_equal_size)), aes(x = .02, label = "not supported"),
              position = position_dodge(width = .48), hjust = 0, size = 2.7, show.legend = FALSE) +
    scale_x_continuous("Share of mover pairs with identical change size", limits = c(0, 1),
                       labels = scales::label_percent(accuracy = 1)) +
    scale_y_discrete(labels = pretty_brand) + scale_color_manual(values = c(`2019` = "#17324D", `2025` = "#E69F00"), name = NULL) +
    scale_shape_manual(values = c(16, 17), name = NULL) + labs(y = NULL) +
    theme(panel.grid.major.y = element_line(color = "#DDE4EA", linewidth = .3))
  page("B2_brand_sync", "B2  Brand-specific common changes", "Simple diesel: same-brand national pairs, 2019 and 2025",
       ggplotGrob(pb), paste(amendment_note, "All brands supported in either displayed year; alphabetical order.",
       "A missing endpoint is not zero. National brand support: at least 20 eligible sites."), 245)
  src <- filter(bs, brand == "galp", year == 2025)
  # Inspect plotted layer by stable source row; geom_point retains the source order.
  check("B2_brand_sync", "sync_size_yearly_main.csv", "2101 / 2025 / within_brand_national / galp",
        "E_equal_size", src$E_equal_size, ggplot_build(pb)$data[[1]]$x[which(bs$brand == "galp" & bs$year == 2025)])
  dec <- dat$decomposition_by_year |> filter(panel == "main") |> mutate(fuel = fuels(fuel_id))
  comp <- c(within_week_share_brand_week = "Brand-week", within_week_share_persistent_site = "Persistent site", within_week_share_residual = "Residual")
  dl <- dec |> pivot_longer(all_of(names(comp)), names_to = "component", values_to = "share") |>
    mutate(component = factor(comp[component], levels = unname(comp)))
  stopifnot(max(abs(rowSums(dec[, names(comp)]) - 1)) < 1e-9)
  pd <- ggplot(dl, aes(year, share, fill = component)) + geom_col(width = .76) + facet_wrap(~fuel, ncol = 1) +
    year_scale() + scale_y_continuous("Share of within-week variance", labels = scales::label_percent()) +
    coord_cartesian(ylim = c(0, 1), expand = FALSE) +
    scale_fill_manual(values = c("Brand-week" = "#17324D", "Persistent site" = "#56B4E9", "Residual" = "#E69F00"), name = NULL) +
    labs(x = NULL, title = "a  Sequential variance shares") + theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    guides(fill = guide_legend(ncol = 1))
  ps <- ggplot(dec, aes(year, sd_within_week_cents)) + geom_line(color = "#0072B2", linewidth = .7) +
    geom_point(color = "#0072B2", size = 1.8) + facet_wrap(~fuel, ncol = 1) + year_scale() +
    scale_y_continuous("Within-week SD (c/l)", limits = c(0, NA)) + labs(x = NULL, title = "b  Price dispersion") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  dg <- ggplotGrob(pd); sg <- ggplotGrob(ps)
  stopifnot(length(dg$heights) == length(sg$heights))
  dg$heights <- sg$heights <- grid::unit.pmax(dg$heights, sg$heights)
  page("B3_decomposition", "B3  Brand patterns and persistent site gaps", "Annual within-week decomposition and dispersion, 2019–2026*",
       gridExtra::arrangeGrob(dg, sg, ncol = 2, widths = c(1.2, 1)),
       paste("Fitting order is an assumption: week → brand-week → site × brand spell.",
       "Shares are sequential, not order-independent; the common week component is removed here.",
       "*2026 is partial. SD is cross-site dispersion, not estimation uncertainty."), 260)
  check("B3_decomposition", "decomposition_by_year.csv", "main / 2101 / 2019", "sd_within_week_cents",
        dec$sd_within_week_cents[dec$fuel_id == 2101 & dec$year == 2019], ggplot_build(ps)$data[[2]]$y[1])
  ranks <- dat$persistence_rank_correlation |> filter(subset == "all") |>
    mutate(fuel = fuels(fuel_id), measure_label = factor(measure_labels[measure], levels = unname(measure_labels)))
  pr <- ggplot(ranks, aes(y1, spearman, color = measure_label, linetype = measure_label, shape = measure_label)) +
    geom_line(linewidth = .6) + geom_point(size = 1.8) + facet_wrap(~fuel, nrow = 1) +
    scale_x_continuous(breaks = 2020:2026, labels = c(paste0(2019:2024, "–", substr(2020:2025, 3, 4)), "2025–26*")) +
    scale_y_continuous("Spearman rank correlation", limits = c(0, 1)) +
    scale_colour_manual(values = measure_cols, name = NULL) + scale_linetype_manual(values = c("solid", "dashed"), name = NULL) +
    scale_shape_manual(values = c(16, 17), name = NULL) + labs(x = NULL, title = "a  Year-to-year persistence: all sites eligible in both years") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom")
  tr <- dat$persistence_quintile_transitions |>
    filter(fuel_id == 2101, measure == "r2_vs_brand_week", group_t == "all", tolower(partial_2026) == "false")
  stopifnot(nrow(tr) == 25, all(abs(tapply(tr$share_row, tr$q0, sum) - 1) < 1e-9))
  ph <- ggplot(tr, aes(q1, q0, fill = share_row)) + geom_tile(color = "white", linewidth = .5) +
    geom_text(aes(label = sprintf("%.1f%%", 100 * share_row), color = share_row > .5), size = 3.4) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "#17324D"), guide = "none") +
    scale_fill_gradient(low = "#F4F7FA", high = "#17324D", limits = c(0, 1), labels = scales::label_percent(), name = "Row share") +
    scale_x_continuous(breaks = 1:5, labels = c("1\nLowest", "2", "3", "4", "5\nHighest")) +
    scale_y_reverse(breaks = 1:5) + coord_equal() +
    labs(x = "Quintile in next year", y = "Quintile in initial year", title = "b  Diesel quintile transitions: relative to brand-week") +
    theme(panel.grid = element_blank())
  page("B4_persistence", "B4  Persistent relative price positions", "Two annual relative-price measures and diesel quintile mobility",
       gridExtra::arrangeGrob(ggplotGrob(pr), ggplotGrob(ph), ncol = 1, heights = c(1, 1.25)),
       paste("Annual position: site mean deviation from national-week (r1) or brand-week (r2) mean.",
       "Rank axis spans 0–1. *2025–26 uses partial 2026. Heatmap pools 2019→2020 through 2024→2025;",
       "all eligible sites, r2; each row sums to 100%. No inferential tests."), 280)
  check("B4_persistence", "persistence_quintile_transitions.csv", "2101 / r2_vs_brand_week / all / false / q0=1 / q1=1", "share_row",
        tr$share_row[tr$q0 == 1 & tr$q1 == 1], as.numeric(sub("%", "", ggplot_build(ph)$data[[2]]$label[tr$q0 == 1 & tr$q1 == 1])) / 100, .0005)
  w <- dat$weekly_series |> mutate(week = as.Date(week), fuel = fuels(fuel_id))
  # Explicit calendar completion preserves any absent input week as a line gap.
  w <- w |> group_by(fuel_id) |> complete(week = seq(min(week), max(week), by = "7 days")) |>
    ungroup() |> mutate(fuel = fuels(fuel_id)) |> arrange(fuel_id, week)
  date_axis <- function() scale_x_date(breaks = as.Date(paste0(2019:2026, "-01-01")),
                                     labels = c(as.character(2019:2025), "2026*"), expand = expansion(mult = c(.005, .01)))
  wl <- function(cols, labels) w |> pivot_longer(all_of(cols), names_to = "series", values_to = "value") |>
    mutate(series = factor(labels[series], levels = unname(labels)))
  gap_labs <- c(gap_supermarket_minus_major = "Supermarket − oil major", gap_other_minus_major = "Other − oil major")
  wg <- wl(names(gap_labs), gap_labs)
  pg <- ggplot(wg, aes(week, value, colour = series, linetype = series)) + geom_hline(yintercept = 0, color = "#8293A3", linewidth = .35) +
    geom_line(linewidth = .4, na.rm = TRUE) + facet_wrap(~fuel, nrow = 1) + date_axis() +
    scale_color_manual(values = c("Supermarket − oil major" = "#0072B2", "Other − oil major" = "#E69F00"), name = NULL) +
    scale_linetype_manual(values = c("solid", "dashed"), name = NULL) +
    labs(y = "Price gap (c/l)", x = NULL, title = "a  Group price gaps")
  sd_labs <- c(sd_relative_to_week = "Relative to national week", sd_within_brand_week = "Relative to brand-week")
  ws <- wl(names(sd_labs), sd_labs)
  pw <- ggplot(ws, aes(week, value, color = series, linetype = series)) + geom_line(linewidth = .4, na.rm = TRUE) +
    facet_wrap(~fuel, nrow = 1) + date_axis() + scale_y_continuous("Cross-site SD (c/l)", limits = c(0, NA)) +
    scale_color_manual(values = measure_cols, name = NULL) + scale_linetype_manual(values = c("solid", "dashed"), name = NULL) +
    labs(x = NULL, title = "b  Relative-price dispersion")
  count_labs <- c(n_major = "Oil major", n_supermarket = "Supermarket", n_other = "Other")
  wn <- wl(names(count_labs), count_labs)
  pn <- ggplot(wn, aes(week, value, color = series, linetype = series)) + geom_line(linewidth = .35, na.rm = TRUE) +
    facet_wrap(~fuel, nrow = 1) + date_axis() + scale_y_continuous("Fresh sites", limits = c(0, NA), breaks = c(0, 1000, 2000)) +
    scale_color_manual(values = group_cols, name = NULL) + scale_linetype_manual(values = c("solid", "dashed", "dotdash"), name = NULL) +
    labs(x = NULL, title = "c  Weekly group composition") + theme(legend.key.width = grid::unit(10, "mm"))
  for (pname in c("pg", "pw", "pn")) {
    assign(pname, get(pname) + theme(axis.text.x = element_text(angle = 45, hjust = 1),
                                     legend.text = element_text(size = 7)) + guides(colour = guide_legend(ncol = 1), linetype = guide_legend(ncol = 1)))
  }
  page("B5_group_prices", "B5  Persistent gaps, changing dispersion", "Weekly fresh Tuesday prices, 2019–2026*; group composition shown below",
       gridExtra::arrangeGrob(ggplotGrob(pg), ggplotGrob(pw), ggplotGrob(pn), ncol = 1, heights = c(1, 1, .72)),
       paste("*2026 is partial, through July. Week labels are Mondays (the first is 31 December 2018).",
       "No smoothing or gap filling. Group gaps and SD are descriptive, not confidence intervals.",
       "Groups: oil majors; identified supermarkets; other including independent, generic and unknown type."), 297)
  src <- dat$weekly_series[1, ]
  check("B5_group_prices", "weekly_series.csv", paste(src$fuel_id, src$week, sep = " / "), "gap_supermarket_minus_major",
        src$gap_supermarket_minus_major, ggplot_build(pg)$data[[2]]$y[1])
  level_labs <- c(mean_major = "Oil major", mean_supermarket = "Supermarket", mean_other = "Other")
  wp <- wl(names(level_labs), level_labs)
  pl <- ggplot(wp, aes(week, value, color = series, linetype = series)) + geom_line(linewidth = .4, na.rm = TRUE) +
    facet_wrap(~fuel, ncol = 1) + date_axis() +
    scale_color_manual(values = group_cols, name = NULL) + scale_linetype_manual(values = c("solid", "dashed", "dotdash"), name = NULL) +
    labs(x = NULL, y = "Mean posted price (c/l)", title = "a  Mean fresh price by group") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  page("B5a_group_price_levels", "B5a  Group price levels", "Weekly means of fresh Tuesday prices; appendix level comparison",
       gridExtra::arrangeGrob(ggplotGrob(pl), ggplotGrob(pn), ncol = 1, heights = c(2, .8)),
       "*2026 is partial. Equal site weights, no smoothing or imputation. Composition varies as shown in the count strip.", 280)
  check("B5a_group_price_levels", "weekly_series.csv", paste(src$fuel_id, src$week, sep = " / "), "mean_major", src$mean_major,
        ggplot_build(pl)$data[[1]]$y[1])

  # Read original CAOP geometry once. st_within is always on full unsimplified polygons.
  mun <- st_read(gpkg, layer = "cont_municipios", quiet = TRUE)
  dis <- st_read(gpkg, layer = "cont_distritos", quiet = TRUE)
  stopifnot(nrow(mun) == 278, nrow(dis) == 18, st_crs(mun)$epsg == 3763,
            st_crs(dis)$epsg == 3763, all(st_is_valid(mun)), all(st_is_valid(dis)))
  sites <- dat$site_persistent_levels
  stopifnot(!anyDuplicated(sites[c("fuel_id", "research_site_id")]), all(is.finite(sites$lat)), all(is.finite(sites$lon)))
  pts <- st_transform(st_as_sf(sites, coords = c("lon", "lat"), crs = 4326, remove = FALSE), 3763)
  alloc <- st_within(pts, mun)
  stopifnot(all(lengths(alloc) <= 1))
  pts$municipality_index <- vapply(alloc, function(x) if (length(x)) x else NA_integer_, integer(1))
  pts$caop_dtmn <- mun$dtmn[pts$municipality_index]
  xy <- st_coordinates(pts); pts$X <- xy[, 1]; pts$Y <- xy[, 2]
  # CAOP 2025 uses NUTS 2024: former AML = Grande Lisboa + Península de Setúbal.
  metro_idx <- list(Lisbon = which(mun$nuts3 %in% c("Grande Lisboa", "Península de Setúbal")),
                    Porto = which(mun$nuts3 == "Área Metropolitana do Porto"))
  stopifnot(length(metro_idx$Lisbon) == 18, length(metro_idx$Porto) == 17)
  metro_boxes <- lapply(metro_idx, function(i) {
    b <- st_bbox(mun[i, ]); c(xmin = unname(b[1]) - 4000, ymin = unname(b[2]) - 4000,
                             xmax = unname(b[3]) + 4000, ymax = unname(b[4]) + 4000)
  })
  # 75 m drawing simplification only, after exact allocation and metro selection.
  mun_draw <- st_simplify(mun, dTolerance = 75, preserveTopology = TRUE)
  dis_draw <- st_simplify(dis, dTolerance = 75, preserveTopology = TRUE)
  b_all <- st_bbox(pts)
  b_land <- st_bbox(dis)
  bbox <- c(xmin = min(b_land[1], b_all[1]) - 5000, ymin = min(b_land[2], b_all[2]) - 5000,
            xmax = max(b_land[3], b_all[3]) + 5000, ymax = max(b_land[4], b_all[4]) + 5000)
  names(bbox) <- c("xmin", "ymin", "xmax", "ymax")
  map_qa <- list(); clipping <- list(); municipality_qa <- list(); metro_qa <- list()
  map_theme <- theme_void(base_family = "sans", base_size = 9) +
    theme(plot.title = element_text(size = 10, face = "bold", color = "#17324D", hjust = 0),
          plot.margin = margin(2, 2, 2, 2), legend.position = "bottom",
          legend.title = element_text(size = 8), legend.text = element_text(size = 7))
  map_scale <- function(lim, name = "Persistent price gap (c/l)") {
    scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0,
                         limits = c(-lim, lim), oob = scales::squish, na.value = "#C6CBCF", name = name,
                         breaks = c(-lim, -lim/2, 0, lim/2, lim),
                         labels = function(x) {
                           z <- sprintf("%.1f", x)
                           z[abs(x + lim) < 1e-8] <- paste0("≤", z[abs(x + lim) < 1e-8])
                           z[abs(x - lim) < 1e-8] <- paste0("≥", z[abs(x - lim) < 1e-8])
                           z
                         },
                         guide = guide_colorbar(barwidth = grid::unit(58, "mm"), barheight = grid::unit(3, "mm"),
                                                title.position = "top", title.hjust = .5))
  }
  rectangle_layers <- lapply(seq_along(metro_boxes), function(k) {
    b <- metro_boxes[[k]]
    list(annotate("rect", xmin = b[1], ymin = b[2], xmax = b[3], ymax = b[4], fill = NA, color = "#22313F", linewidth = .35),
         annotate("text", x = b[1], y = b[4] + 3500, label = names(metro_boxes)[k], hjust = 0, vjust = 0, size = 2.6, color = "#17324D"))
  })
  for (fuel in c(2101, 3201)) {
    p_f <- pts[pts$fuel_id == fuel, ]; raw_f <- sites[sites$fuel_id == fuel, ]
    expected_n <- if (fuel == 2101) 2922L else 2910L
    stopifnot(nrow(p_f) == expected_n, sum(p_f$service_area == 1) == 144L)
    absent <- st_drop_geometry(p_f[is.na(p_f$municipality_index), c("research_site_id", "lat", "lon", "district", "municipality")])
    print(absent)
    map_qa[[as.character(fuel)]] <- list(input_rows = nrow(raw_f), national_map_points = nrow(p_f),
       unique_sites = length(unique(p_f$research_site_id)), service_areas = sum(p_f$service_area == 1),
       assigned_municipality = sum(!is.na(p_f$municipality_index)), unassigned_municipality = nrow(absent),
       unassigned_sites = absent, accounting_pass = sum(!is.na(p_f$municipality_index)) + nrow(absent) == nrow(p_f))
    fuelname <- if (fuel == 2101) "diesel" else "gasoline"  # D-084: gasoline files named B6_map_gasoline_brand etc.
    fuellab <- fuel_labels[as.character(fuel)]
    for (v in c("brand", "national")) {
      col <- if (v == "brand") "persistent_r2_vs_brand_week" else "persistent_r1_vs_national_week"
      stopifnot(!any(is.infinite(p_f[[col]])))
      # Undefined r2 values already exist in the source (no supported brand-week).
      # Preserve every site as a grey point; never impute or silently drop it.
      missing_value <- !is.finite(p_f[[col]])
      qu <- unname(quantile(p_f[[col]], c(.02, .98), type = 7, na.rm = TRUE))
      lim <- max(abs(qu))
      mapname <- paste0(if (v == "brand") "B6_map_" else "B7_map_", fuelname, if (v == "brand") "_brand" else "_national")
      clipping[[mapname]] <- list(column = col, quantile_type = 7, p02 = qu[1], p98 = qu[2], symmetric_limits = c(-lim, lim),
                                  clipped_below = sum(p_f[[col]] < -lim, na.rm = TRUE), clipped_above = sum(p_f[[col]] > lim, na.rm = TRUE),
                                  missing_grey_points = sum(missing_value),
                                  missing_site_ids = as.character(p_f$research_site_id[missing_value]))
      p_f$gap <- p_f[[col]]
      p_f$site_type <- factor(p_f$service_area, levels = c(0, 1), labels = c("Other site", "Service area"))
      point_map <- function(box, title, show_legend, main = FALSE) {
        q <- ggplot() + geom_sf(data = dis_draw, fill = "#EDF0F2", color = "#89949B", linewidth = .17) +
          geom_point(data = st_drop_geometry(p_f), aes(X, Y, fill = gap, shape = site_type),
                     size = if (main) 1.05 else 1.8, stroke = .15, colour = "#253746", alpha = 1) +
          scale_shape_manual(values = c("Other site" = 21, "Service area" = 24), name = NULL) +
          map_scale(lim) + coord_sf(crs = st_crs(3763), default_crs = st_crs(3763),
                                     xlim = box[c(1, 3)], ylim = box[c(2, 4)], expand = FALSE, datum = NA) +
          labs(title = title) + map_theme
        if (main) q <- q + rectangle_layers
        if (!show_legend) q <- q + theme(legend.position = "none")
        q
      }
      pm <- point_map(bbox, "Mainland Portugal", TRUE, TRUE)
      pi_l <- point_map(metro_boxes$Lisbon, "Lisbon metropolitan area", FALSE)
      pi_p <- point_map(metro_boxes$Porto, "Porto metropolitan area", FALSE)
      # Count only the national layer, not the repeated points in insets.
      built <- ggplot_build(pm)$data[[2]]
      stopifnot(nrow(built) == nrow(p_f), !anyNA(built$x), !anyNA(built$y))
      stopifnot(all(built$x >= bbox[1] & built$x <= bbox[3]), all(built$y >= bbox[2] & built$y <= bbox[4]))
      body <- gridExtra::arrangeGrob(ggplotGrob(pm),
             gridExtra::arrangeGrob(ggplotGrob(pi_p), ggplotGrob(pi_l), ncol = 1), ncol = 2, widths = c(1.15, 1))
      cap <- sprintf(paste("Site mean of eligible annual relative positions, 2019–2025 (at least two years).",
                 "r%s: relative to %s. All %s sites shown; %s service areas (triangles); %s undefined values grey.",
                 "Symmetric color limits ±%.2f c/l from the 2nd/98th percentiles; %s lower and %s upper values clipped to endpoint colors.",
                 "Inset boxes use metropolitan municipality extents. CAOP 2025, EPSG:3763; local rendering only."),
                 if (v == "brand") "2" else "1", if (v == "brand") "each year's brand-week" else "national week",
                 nrow(p_f), sum(p_f$service_area == 1), sum(missing_value), lim,
                 sum(p_f$gap < -lim, na.rm = TRUE), sum(p_f$gap > lim, na.rm = TRUE))
      page(mapname, paste(if (v == "brand") "B6" else "B7", " Persistent site price gaps"),
           paste(fuellab, "— relative to", if (v == "brand") "brand-week means" else "national-week means"), body, cap, 297)
      check(mapname, "site_persistent_levels.csv", paste(fuel, raw_f$research_site_id[1], sep = " / "), col,
            raw_f[[col]][1], pm$layers[[2]]$data$gap[1])
      # Check actual mapped color against the scale, not just the untransformed source.
      scale_obj <- ggplot_build(pm)$plot$scales$get_scales("fill")
      stopifnot(identical(built$fill[1], scale_obj$map(raw_f[[col]][1])))
    }
    metro_qa[[as.character(fuel)]] <- lapply(metro_boxes, function(b) list(
      bbox_epsg3763 = as.list(b), plotted_sites = sum(p_f$X >= b[1] & p_f$X <= b[3] & p_f$Y >= b[2] & p_f$Y <= b[4])))
    # Polygon allocation above is strict st_within; no nearest/name fallback.
    pflat <- st_drop_geometry(p_f)
    mu <- pflat |> filter(!is.na(municipality_index)) |> group_by(municipality_index) |>
      summarise(n = n(), n_r2 = sum(is.finite(persistent_r2_vs_brand_week)),
                n_r1 = sum(is.finite(persistent_r1_vs_national_week)),
                r2 = median(persistent_r2_vs_brand_week, na.rm = TRUE),
                r1 = median(persistent_r1_vs_national_week, na.rm = TRUE), .groups = "drop")
    md <- mun_draw |> mutate(municipality_index = row_number()) |> left_join(mu, by = "municipality_index")
    md$n[is.na(md$n)] <- 0L
    md$n_r1[is.na(md$n_r1)] <- 0L; md$n_r2[is.na(md$n_r2)] <- 0L
    md$r1[md$n_r1 < 3] <- NA_real_; md$r2[md$n_r2 < 3] <- NA_real_
    supported <- md$n_r2 >= 3
    # Same within-fuel limit across the two municipality versions for honest comparison.
    m_quantiles <- lapply(c("r2", "r1"), function(z) unname(quantile(md[[z]], c(.02, .98), type = 7, na.rm = TRUE)))
    mlim <- max(abs(unlist(m_quantiles)))
    muni_map <- function(column, title) ggplot(md) + geom_sf(aes(fill = .data[[column]]), colour = "white", linewidth = .1) +
      geom_sf(data = dis_draw, fill = NA, color = "#75828A", linewidth = .18) + map_scale(mlim, "Municipality median (c/l)") +
      coord_sf(crs = st_crs(3763), xlim = bbox[c(1,3)], ylim = bbox[c(2,4)], expand = FALSE, datum = NA) +
      labs(title = title) + map_theme
    m2 <- muni_map("r2", "ii  Relative to brand-week")
    m1 <- muni_map("r1", "i  Relative to national week")
    nm <- paste0("B8_map_", fuelname, "_municipality")
    municipality_qa[[as.character(fuel)]] <- list(total_polygons = nrow(md), supported_at_least_3 = sum(supported),
      supported_r1_at_least_3 = sum(md$n_r1 >= 3), grey_fewer_than_3_r2 = sum(!supported),
      grey_fewer_than_3_r1 = sum(md$n_r1 < 3), allocated_sites = sum(mu$n),
      available_r2_sites = sum(mu$n_r2), available_r1_sites = sum(mu$n_r1),
      median_weight = "one site, one observation; available finite values only; at least three finite values per displayed median",
      common_symmetric_limits = c(-mlim, mlim), p02_p98_r2 = m_quantiles[[1]], p02_p98_r1 = m_quantiles[[2]],
      clipped_r2 = sum(abs(md$r2) > mlim, na.rm = TRUE), clipped_r1 = sum(abs(md$r1) > mlim, na.rm = TRUE))
    page(nm, "B8  Persistent gaps by municipality", paste(fuellab, "— median persistent relative price, 2019–2025"),
         gridExtra::arrangeGrob(ggplotGrob(m2), ggplotGrob(m1), ncol = 2),
         sprintf(paste("Unweighted median of sites strictly within each original CAOP polygon (st_within); no name matching.",
           "Grey: fewer than three nonmissing sites (r2: %s; r1: %s of 278 municipalities); %s sites unassigned.",
           "Common symmetric limits ±%.2f c/l span both maps' 2nd/98th percentiles; outside colors clipped (%s r2, %s r1).",
           "Thin district boundaries; CAOP 2025 / EPSG:3763. No tiles or external services."),
           sum(!supported), sum(md$n_r1 < 3), sum(is.na(p_f$municipality_index)), mlim,
           sum(abs(md$r2) > mlim, na.rm = TRUE), sum(abs(md$r1) > mlim, na.rm = TRUE)), 297)
    idx <- which(supported)[1]
    raw_median <- median(raw_f$persistent_r2_vs_brand_week[p_f$municipality_index %in% idx], na.rm = TRUE)
    check(nm, "site_persistent_levels.csv", paste(fuel, "CAOP dtmn", md$dtmn[idx], "r2 median", sep = " / "),
          "persistent_r2_vs_brand_week", raw_median, m2$data$r2[idx])
    stopifnot(nrow(ggplot_build(m2)$data[[1]]) == 278L, sum(mu$n) + nrow(absent) == expected_n)
  }
  # Recheck every input after drawing, including the large local boundary package.
  stopifnot(identical(input_hashes, setNames(vapply(inputs, sha, character(1)), inputs)))
  manifest <- list(task = "D-078 Part B figures; implementation and output QA only",
    created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    reproduction_command = "Rscript research_v2/code/plot_part_B.R (new/empty B figure destination required)",
    overwrite_policy = "Refuse if any target already exists; never overwrite pre-existing figures",
    code = list(path = code, sha256 = sha(code)),
    specifications = lapply(seq_along(spec), function(i) list(path = spec[i], expected_sha256 = expected_spec[i],
                                         actual_sha256 = sha(spec[i]), pass = TRUE)),
    inputs = lapply(inputs, function(p) list(path = p, sha256 = unname(input_hashes[p]), bytes = unname(file.info(p)$size))),
    upstream_output_hash_checks = upstream_checks, input_immutability_pass = TRUE,
    software = list(R = R.version.string, platform = R.version$platform,
      packages = setNames(lapply(packages, function(p) as.character(packageVersion(p))), packages),
      spatial_libraries = as.list(sf::sf_extSoftVersion()), font = "verified generic sans fallback"),
    outputs = output_meta, numeric_spot_checks = spotchecks,
    map_count_checks = map_qa, metropolitan_insets = list(
      definition = "CAOP nuts3: Porto = Área Metropolitana do Porto (17); Lisbon = Grande Lisboa + Península de Setúbal (18), NUTS 2024 split of AML",
      municipalities = lapply(metro_idx, function(i) as.character(mun$municipio[i])), fuel_counts = metro_qa),
    map_clipping = clipping, municipality_aggregation = municipality_qa,
    display_geometry = "75 m topology-preserving simplification only for drawing; original CAOP polygons for st_within and metro extents",
    privacy = "All DGEG coordinates rendered locally; no tiles, geocoding, network calls or external services",
    interpretation = "Descriptive only; synchronisation does not prove central pricing; r2 is relative to each year's record-based brand proxy",
    deviations = c("Parent owns docs/CROSS_CHAT_COORDINATION.md; deliberately not edited by this worker.",
      "Manuscript integration is outside this implementation-only delegation; no non-B files edited.",
      "Source r2 is undefined for 20 diesel / 19 gasoline sites (r2_years=0); all remain grey on point maps. Municipality medians use available finite values and require three finite values per version; no imputation.",
      "Municipality maps share a within-fuel symmetric scale spanning both versions' 2nd/98th percentiles, to preserve comparison.",
      "Missing patchwork/pdftools/png packages were not installed; gridExtra/grid and Cairo/ragg are used instead."),
    development_log = c("Fixed initial JSON manifest expected-hash list/character mismatch before any export.",
      "Fixed floating-point stacked-bar scale censoring using coordinate limits, not data limits.",
      "Retained source-missing r2 as grey points instead of failing or excluding sites.",
      "Partial development exports preserved only in the assigned scratch directory; pre-task A figures and other artifacts untouched."),
    validation = list(numerical_checks_pass = TRUE, all_13_figures_exported = length(pages) == 13L,
                      output_file_count = length(output_meta), visual_review = "pending manual inspection of every PNG; PDF render QA pending"))
  jsonlite::write_json(manifest, file.path(out, "B_figures_manifest.json"), pretty = TRUE, auto_unbox = TRUE, null = "null", digits = 16)
  invisible(list(pages = pages, manifest = manifest))
}

# Export QA only: the embedded Python does not access research inputs, estimate
# statistics or transform analytical data. It inspects and rasterizes local PDF
# and PNG artifacts. Keep this exact executed helper in the saved R source.
validate_part_B_exports <- function(scratch) {
  dir.create(scratch, recursive = TRUE, showWarnings = FALSE)
  py <- paste(c(
    "import fitz, PIL, json, pathlib, sys, math",
    "from PIL import Image, ImageOps, ImageDraw",
    "root=pathlib.Path(sys.argv[1]); out=pathlib.Path(sys.argv[2]); rows=[]; thumbs=[]",
    "m=json.loads((root/'B_figures_manifest.json').read_text(encoding='utf-8'))",
    "for item in m['outputs']:",
    " if not item['path'].endswith('.pdf'): continue",
    " p=pathlib.Path(item['path']); doc=fitz.open(p); assert len(doc)==1",
    " page=doc[0]; w=page.rect.width*25.4/72; h=page.rect.height*25.4/72",
    # Cairo rounds its PDF media box to integer PostScript points (1/72 inch).
    " assert abs(w-item['width_mm'])<0.36 and abs(h-item['height_mm'])<0.36 and h>w",
    " text=page.get_text(); assert p.stem.split('_')[0] in text and 'Source:' in text",
    " outside=[]",
    " for block in page.get_text('dict')['blocks']:",
    "  if 'lines' not in block: continue",
    "  for line in block['lines']:",
    "   for span in line['spans']:",
    "    x0,y0,x1,y1=span['bbox']",
    "    if min(x0,y0)<-0.5 or x1>page.rect.width+0.5 or y1>page.rect.height+0.5: outside.append(span['text'])",
    " assert not outside, (p.name,outside)",
    " png=Image.open(p.with_suffix('.png')); px_dpi=png.info.get('dpi')",
    " assert png.width==int(item['width_mm']/25.4*300) and png.height==int(item['height_mm']/25.4*300)",
    " assert px_dpi and all(abs(x-300)<0.1 for x in px_dpi)",
    " pix=page.get_pixmap(matrix=fitz.Matrix(1.5,1.5)); rendered=out/(p.stem+'_pdf.png'); pix.save(rendered)",
    " im=Image.open(rendered).convert('RGB'); im.thumbnail((360,510)); tile=Image.new('RGB',(380,550),'white'); tile.paste(im,((380-im.width)//2,25)); ImageDraw.Draw(tile).text((6,6),p.stem,fill='#17324D'); thumbs.append(tile)",
    " rows.append({'path':str(p).replace(chr(92),'/'),'pages':1,'width_mm':w,'height_mm':h,'png_width':png.width,'png_height':png.height,'png_dpi':px_dpi,'text_outside_page':outside,'rendered_pdf':str(rendered).replace(chr(92),'/'),'pass':True})",
    "for start in range(0,len(thumbs),4):",
    " sheet=Image.new('RGB',(760,1100),'#e9edf0')",
    " for k,im in enumerate(thumbs[start:start+4]): sheet.paste(im,((k%2)*380,(k//2)*550))",
    " sheet.save(out/('pdf_contact_'+str(start//4+1)+'.png'))",
    "(out/'export_qa.json').write_text(json.dumps({'fitz':fitz.VersionBind,'Pillow':PIL.__version__,'outputs':rows},indent=2),encoding='utf-8')",
    "print(str(out/'export_qa.json'))"
  ), collapse = "\n")
  py_path <- file.path(scratch, "validate_B_exports.py")
  writeLines(py, py_path, useBytes = TRUE)
  result <- system2("python", c(shQuote(normalizePath(py_path, winslash = "/")),
                                shQuote("research_v2/figures"), shQuote(normalizePath(scratch, winslash = "/"))),
                    stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(result, "status"))) stop(paste(result, collapse = "\n"))
  qa <- jsonlite::read_json(file.path(scratch, "export_qa.json"), simplifyVector = FALSE)
  stopifnot(length(qa$outputs) == 13L)
  qa
}

# Manual review is appended only after inspecting the actual current export bytes.
# Review notes must be supplied explicitly; they are not inferred from successful export.
record_part_B_visual_review <- function(notes, pdf_validation, geography_note) {
  p <- "research_v2/figures/B_figures_manifest.json"
  m <- jsonlite::read_json(p, simplifyVector = FALSE)
  sha <- function(p) digest::digest(file = p, algo = "sha256")
  stopifnot(length(notes) == 13L)
  for (i in seq_along(m$outputs)) {
    o <- m$outputs[[i]]
    stopifnot(identical(sha(o$path), o$sha256))
    nm <- tools::file_path_sans_ext(basename(o$path))
    stopifnot(nm %in% names(notes))
    o$visual_review <- list(status = "inspected", note = notes[[nm]])
    m$outputs[[i]] <- o
  }
  m$code$sha256 <- sha(m$code$path)
  m$validation$visual_review <- "All 13 PNG pages individually inspected; all PDF pages rendered and inspected against PNG exports"
  m$validation$pdf_validation <- pdf_validation
  m$validation$reviewed_utc <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  m$descriptive_geography_note <- geography_note
  jsonlite::write_json(m, p, pretty = TRUE, auto_unbox = TRUE, null = "null", digits = 16)
  invisible(m)
}

# Saved record of the review actually performed on 2026-11-19. This is a manual
# review entry point, not an automatic assertion that any future render was seen.
# The reviewer must inspect the current outputs before invoking it again.
complete_part_B_review_20261119 <- function(scratch) {
  notes <- list(
    B1_synchronisation = "Both fuel panels, three redundant line/point encodings, 0–100% axis and post-result note legible; partial 2026 marked.",
    B1a_synchronisation_constant_panel = "Constant-panel fuel comparison, line keys and partial-year note legible; same scales as B1.",
    B2_brand_sync = "Alphabetical endpoint dots legible; unsupported 2019 Auchan/Shell explicitly missing, not zero; year keys distinct.",
    B3_decomposition = "All 16 complete stacked bars present, two fuel rows aligned with SD panels; fitting-order qualification visible.",
    B4_persistence = "Rank panels and all 25 heatmap labels legible; full 0–1 correlation scale; partial year excluded from heatmap as captioned.",
    B5_group_prices = "Gap, dispersion and narrow composition strip readable for both fuels; no smoothing; group/relative-price legends distinct.",
    B5a_group_price_levels = "Two fuel level panels and group count strip readable; common price scale, three redundant group encodings.",
    B6_map_diesel_brand = "Mainland and separate Porto/Lisbon insets clear without obscuring national areas; triangles and clipped-tail legend readable; 20 source-missing r2 grey.",
    B7_map_diesel_national = "National-relative map and both metro insets legible; service-area markers distinct; zero-centred scale with explicit tail endpoints.",
    B8_map_diesel_municipality = "Both municipality versions upright and aligned; identical scales; grey unsupported areas and clipping counts disclosed.",
    B6_map_gasoline_brand = "Gasoline brand-relative main/inset maps readable; service triangles and tail legend distinct; 19 source-missing r2 grey.",
    B7_map_gasoline_national = "Gasoline national-relative main/inset maps clear; no inset overlap with national map; partial-value clipping explicit.",
    B8_map_gasoline_municipality = "Gasoline municipality pair legible with common diverging scale and disclosed grey support threshold."
  )
  qa <- jsonlite::read_json(file.path(scratch, "export_qa.json"), simplifyVector = FALSE)
  stopifnot(length(qa$outputs) == 13L, all(vapply(qa$outputs, function(x) isTRUE(x$pass), logical(1))))
  qa$method <- "All PDFs rasterized locally by PyMuPDF; all 13 pages inspected on four contact sheets against individually inspected 300-dpi PNGs. Full text bounds, one-page count and PNG metadata also checked."
  qa$dimension_tolerance_mm <- .36
  qa$dimension_note <- "Requested width 210 mm; Cairo PDF media boxes round to whole PostScript points (actual width 209.903 mm). PNGs use 300 dpi and device integer pixel rounding."
  m <- record_part_B_visual_review(notes, qa,
    paste("Visual description only: Lisbon shows a cluster of positive relative gaps on the north side of the Tagus estuary",
          "and more negative gaps to its south, including within-brand gaps. Municipality maps are spatially patchy;",
          "there is no simple uniform north–south gradient. These are descriptive impressions, not spatial tests or causal results."))
  sha <- function(p) digest::digest(file = p, algo = "sha256")
  stopifnot(all(vapply(m$inputs, function(x) identical(sha(x$path), x$sha256), logical(1))),
            all(vapply(m$outputs, function(x) identical(sha(x$path), x$sha256), logical(1))),
            identical(sha(m$code$path), m$code$sha256), length(m$numeric_spot_checks) == 13L,
            all(vapply(m$numeric_spot_checks, function(x) isTRUE(x$pass), logical(1))))
  invisible(m)
}

if (sys.nframe() == 0L) run_part_B_figures()
