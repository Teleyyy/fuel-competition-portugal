# Thesis descriptive products from the active working release.
# Run from the repository root. No data, price treatment, or manuscript edits occur here.

library(data.table)
library(ggplot2)
library(jsonlite)
source(".agents/skills/r-scientific-visualisation/assets/r_visualisation_theme.R")

thesis_fuels <- c(
  "2101" = "Simple diesel",
  "2105" = "Additive diesel",
  "3201" = "Simple gasoline 95",
  "3400" = "Gasoline 98"
)
thesis_main_fuels <- c("2101", "3201")
thesis_event_ids <- c("E005", "E009", "E010", "E020", "E023")
thesis_tolerance <- 1e-12

thesis_md5 <- function(paths) unname(tools::md5sum(paths))

read_thesis_pointer <- function() {
  pointer <- jsonlite::fromJSON("analysis/ACTIVE_DATASET.json", simplifyVector = TRUE)
  stopifnot(
    identical(pointer$release, "working_v1"),
    identical(pointer$price_column, "price_analysis"),
    identical(pointer$key, c("research_site_id", "Date", "FuelId")),
    file.exists(pointer$manifest), file.exists(pointer$prices), file.exists(pointer$development)
  )
  pointer
}

read_thesis_prices <- function(scope, pointer) {
  columns <- c("research_site_id", "Date", "FuelId", pointer$price_column)
  if (scope == "dev_2025") {
    input <- paste0(tools::file_path_sans_ext(pointer$development), ".csv")
    stopifnot(file.exists(input))
    prices <- data.table::fread(
      input, select = columns,
      colClasses = c(research_site_id = "character", Date = "character", FuelId = "character", price_analysis = "numeric"),
      showProgress = interactive()
    )
  } else {
    input <- pointer$prices
    if (!requireNamespace("arrow", quietly = TRUE)) {
      stop(
        "The full working_v1 panel is Parquet. Select an R environment with the approved 'arrow' package, then rerun run_thesis_descriptives('full'). The 2025 development run remains available without Arrow.",
        call. = FALSE
      )
    }
    prices <- data.table::as.data.table(arrow::read_parquet(input, col_select = tidyselect::all_of(columns)))
  }
  data.table::setnames(prices, pointer$price_column, "price_analysis")
  prices[, Date := as.Date(Date)]
  prices[, FuelId := as.character(FuelId)]
  prices
}

summarise_thesis_daily <- function(prices, period) {
  observed <- prices[, .(
    observed_location_fuel_days = .N,
    eligible_price_count = sum(!is.na(price_analysis)),
    mean_price = if (all(is.na(price_analysis))) NA_real_ else mean(price_analysis, na.rm = TRUE),
    median_price = if (all(is.na(price_analysis))) NA_real_ else median(price_analysis, na.rm = TRUE),
    p10_price = if (all(is.na(price_analysis))) NA_real_ else quantile(price_analysis, 0.10, type = 7, names = FALSE, na.rm = TRUE),
    p90_price = if (all(is.na(price_analysis))) NA_real_ else quantile(price_analysis, 0.90, type = 7, names = FALSE, na.rm = TRUE)
  ), by = .(Date, FuelId)]
  grid <- data.table::CJ(Date = seq(period[1], period[2], by = "day"), FuelId = names(thesis_fuels))
  daily <- merge(grid, observed, by = c("Date", "FuelId"), all.x = TRUE, sort = TRUE)
  for (column in c("observed_location_fuel_days", "eligible_price_count")) {
    data.table::set(daily, which(is.na(daily[[column]])), column, 0L)
  }
  daily[, p90_minus_p10 := p90_price - p10_price]
  daily
}

summarise_thesis_overview <- function(prices, daily) {
  overview <- prices[, .(
    first_observed_date = min(Date), last_observed_date = max(Date),
    distinct_research_locations = uniqueN(research_site_id),
    observed_location_fuel_days = .N,
    nonmissing_price_observations = sum(!is.na(price_analysis)),
    missing_analysis_prices_present_rows = sum(is.na(price_analysis))
  ), by = FuelId]
  daily_counts <- daily[, .(
    daily_nonmissing_price_count_median = median(eligible_price_count),
    daily_nonmissing_price_count_min = min(eligible_price_count),
    daily_nonmissing_price_count_max = max(eligible_price_count)
  ), by = FuelId]
  overview <- merge(overview, daily_counts, by = "FuelId", all.x = TRUE)
  overview[, fuel := unname(thesis_fuels[FuelId])]
  data.table::setcolorder(overview, c("FuelId", "fuel", setdiff(names(overview), c("FuelId", "fuel"))))
  overview[order(match(FuelId, names(thesis_fuels)))]
}

validate_thesis_inputs <- function(prices, daily, period, scope) {
  stopifnot(
    !anyDuplicated(prices, by = c("research_site_id", "Date", "FuelId")),
    setequal(unique(prices$FuelId), names(thesis_fuels)),
    identical(range(prices$Date), period),
    nrow(daily) == length(seq(period[1], period[2], by = "day")) * length(thesis_fuels),
    all(daily$observed_location_fuel_days >= daily$eligible_price_count),
    all(is.na(daily$p10_price) | daily$p10_price <= daily$median_price),
    all(is.na(daily$median_price) | daily$median_price <= daily$p90_price),
    all(is.na(daily$p90_minus_p10) | daily$p90_minus_p10 >= 0)
  )
  if (scope == "dev_2025") stopifnot(nrow(prices) == 3155352L)
  invisible(TRUE)
}

check_thesis_geography <- function(prices) {
  metadata <- data.table::fread(
    "data/derived/working_v1/station_metadata.csv",
    select = c("research_site_id", "district"),
    colClasses = c(research_site_id = "character", district = "character")
  )
  site_district <- metadata[, .(district_values = uniqueN(district[!is.na(district) & nzchar(district)])), by = research_site_id]
  panel_sites <- unique(prices$research_site_id)
  inventory <- data.table::fread("outputs/working_v1/geography_inventory.csv")
  data.table(
    check = c("panel_sites_in_metadata", "panel_sites_with_one_current_district", "districts_in_metadata", "district_inventory_source_ids"),
    value = c(
      sum(panel_sites %in% site_district$research_site_id),
      sum(site_district[match(panel_sites, research_site_id), district_values] == 1L, na.rm = TRUE),
      uniqueN(metadata$district), sum(inventory$source_ids)
    ),
    expected = c(length(panel_sites), length(panel_sites), 18L, 3746L),
    interpretation = c(
      "Selected research-location proxies have a metadata link.",
      "Each linked proxy has one current district; no historical-boundary claim.",
      "Current mainland metadata inventory; no geographic exclusion applied.",
      "Registry source-record inventory; not a physical-station census."
    )
  )
}

read_thesis_events <- function(period) {
  events <- data.table::fread("analysis/events/fuel_market_events_v1.csv")
  events[, event_date := as.Date(event_date)]
  selected <- events[event_id %in% thesis_event_ids & event_date >= period[1] & event_date <= period[2]]
  data.table::setorderv(selected, "event_date")
  stopifnot(setequal(selected$event_id, thesis_event_ids[thesis_event_ids %in% selected$event_id]))
  selected[, short_label := event_id]
  selected
}

make_thesis_plots <- function(daily, events, scope) {
  main_daily <- copy(daily[FuelId %in% thesis_main_fuels])
  main_daily[, fuel := factor(thesis_fuels[FuelId], levels = thesis_fuels[thesis_main_fuels])]
  colour_values <- c("Simple diesel" = viz_colors[["navy"]], "Simple gasoline 95" = viz_colors[["orange"]])
  line_values <- c("Simple diesel" = "solid", "Simple gasoline 95" = "dashed")
  label <- if (scope == "full") "2019-01-01 to 2026-07-27" else "2025 development check"

  event_labels <- c(E005 = "COVID-19", E009 = "Russia invasion", E010 = "ISP relief", E020 = "Israel-Iran escalation", E023 = "Hormuz disruption")
  event_caption <- if (nrow(events)) paste("Event markers:", paste(sprintf("%s = %s", events$event_id, event_labels[events$event_id]), collapse = "; ")) else "No selected event falls in this displayed range."
  event_caption <- paste(strwrap(event_caption, width = 80), collapse = "
")
  price_plot <- ggplot(main_daily, aes(Date, median_price, colour = fuel, linetype = fuel)) +
    geom_line(linewidth = 0.45, na.rm = FALSE) +
    scale_colour_manual(values = colour_values) + scale_linetype_manual(values = line_values) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(mult = c(0.01, 0.04))) +
    scale_y_continuous(labels = function(x) sprintf("%.2f", x)) +
    labs(
      title = "Daily median prices: simple diesel and gasoline 95",
      subtitle = paste(label, "| shared nominal EUR/l scale"),
      x = NULL, y = "Median analysis price (EUR/l)", colour = NULL, linetype = NULL,
      caption = paste(
        "DGEG working_v1; price_analysis; equal weight per observed research-location proxy.",
        "Daily medians of nonmissing observed prices; nominal EUR/l; no missing-day imputation.",
        event_caption,
        "Markers are contextual annotations, not causal attribution.", sep = "\n"
      )
    ) + theme_research(mode = "report", legend = "bottom")
  if (nrow(events)) {
    price_plot <- price_plot +
      geom_vline(data = events, aes(xintercept = event_date),
                 colour = viz_colors[["steel"]], linewidth = 0.35, linetype = "dotted")
  }
  coverage_long <- rbind(
    data.table(Date = main_daily$Date, fuel = main_daily$fuel,
               count_type = "Published rows", count = main_daily$observed_location_fuel_days),
    data.table(Date = main_daily$Date, fuel = main_daily$fuel,
               count_type = "Eligible prices", count = main_daily$eligible_price_count)
  )
  coverage_plot <- ggplot(coverage_long, aes(Date, count, colour = fuel, linetype = count_type)) +
    geom_line(linewidth = 0.4, na.rm = FALSE) +
    scale_colour_manual(values = colour_values) +
    scale_linetype_manual(values = c("Published rows" = "solid", "Eligible prices" = "dashed")) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(mult = c(0.01, 0.01))) +
    labs(
      title = "Daily reporting coverage", subtitle = paste(label, "| shared count scale"),
      x = NULL, y = "Research-location proxy observations", colour = NULL, linetype = NULL,
      caption = paste(
        "Published rows include observations with analytically missing prices.",
        "Reporting gaps do not establish closures or fuel unavailability.",
        "DGEG working_v1; no invented station census or missing-day imputation.", sep = "\n"
      )
    ) + theme_research(mode = "report", legend = "bottom") + theme(legend.box = "vertical")

  dispersion_plot <- ggplot(main_daily, aes(Date, p90_minus_p10, colour = fuel, linetype = fuel)) +
    geom_line(linewidth = 0.45, na.rm = FALSE) +
    scale_colour_manual(values = colour_values) + scale_linetype_manual(values = line_values) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(mult = c(0.01, 0.01))) +
    scale_y_continuous(limits = c(0, NA), labels = function(x) sprintf("%.2f", x)) +
    labs(
      title = "Within-day price dispersion", subtitle = paste(label, "| p90 minus p10 on a shared EUR/l scale"),
      x = NULL, y = "p90 − p10 (EUR/l)", colour = NULL, linetype = NULL,
      caption = paste(
        "Unweighted cross-sectional dispersion among observed nonmissing prices.",
        "This is not a confidence interval, sales-weighted distribution, or within-location price change.",
        "DGEG working_v1; no missing-day imputation.", sep = "\n"
      )
    ) + theme_research(mode = "report", legend = "bottom")
  list(price_paths = price_plot, reporting_coverage = coverage_plot, price_dispersion = dispersion_plot)
}

validate_thesis_plots <- function(result) {
  main_daily <- result$daily[FuelId %in% thesis_main_fuels]
  price_layer <- ggplot_build(result$plots$price_paths)$data[[1]]
  coverage_layer <- ggplot_build(result$plots$reporting_coverage)$data[[1]]
  dispersion_layer <- ggplot_build(result$plots$price_dispersion)$data[[1]]
  stopifnot(
    isTRUE(all.equal(sort(price_layer$y), sort(main_daily$median_price), tolerance = thesis_tolerance)),
    isTRUE(all.equal(sort(coverage_layer$y), sort(c(main_daily$observed_location_fuel_days, main_daily$eligible_price_count)), tolerance = thesis_tolerance)),
    isTRUE(all.equal(sort(dispersion_layer$y), sort(main_daily$p90_minus_p10), tolerance = thesis_tolerance))
  )
  invisible(TRUE)
}

export_thesis_descriptives <- function(result) {
  scope <- result$scope
  output_dir <- result$output_dir
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  write.csv(result$daily, file.path(output_dir, "daily_four_fuel_summary.csv"), row.names = FALSE)
  write.csv(result$overview, file.path(output_dir, "four_fuel_overview.csv"), row.names = FALSE)
  write.csv(result$geography_check, file.path(output_dir, "geography_check.csv"), row.names = FALSE)
  write.csv(result$events, file.path(output_dir, "selected_events.csv"), row.names = FALSE)

  export_stems <- if (scope == "full") {
    dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
    dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
    write.csv(result$overview, "outputs/tables/descriptive_data_overview_v1.csv", row.names = FALSE)
    write_thesis_latex_table(result$overview, "outputs/tables/descriptive_data_overview_v1.tex")
    c(
      price_paths = "outputs/figures/price_paths_full_v1",
      reporting_coverage = "outputs/figures/reporting_coverage_full_v1",
      price_dispersion = "outputs/figures/price_dispersion_full_v1"
    )
  } else {
    c(
      price_paths = file.path(output_dir, "price_paths_dev_2025"),
      reporting_coverage = file.path(output_dir, "reporting_coverage_dev_2025"),
      price_dispersion = file.path(output_dir, "price_dispersion_dev_2025")
    )
  }
  for (name in names(export_stems)) for (extension in c("png", "pdf")) {
    save_research_plot(result$plots[[name]], paste0(export_stems[[name]], ".", extension), width_mm = 190, height_mm = 120)
  }

  if (scope == "full") {
    development_path <- "outputs/descriptive_chapter_v1/dev_2025/daily_four_fuel_summary.csv"
    if (file.exists(development_path)) {
      development <- data.table::fread(development_path)
      development[, Date := as.Date(Date)]
      full_2025 <- result$daily[Date >= as.Date("2025-01-01") & Date <= as.Date("2025-12-31")]
      development[, FuelId := as.character(FuelId)]
      full_2025[, FuelId := as.character(FuelId)]
      data.table::setorderv(development, c("Date", "FuelId"))
      data.table::setorderv(full_2025, c("Date", "FuelId"))
      numeric_columns <- c("mean_price", "median_price", "p10_price", "p90_price", "p90_minus_p10")
      equal_numeric <- all(vapply(numeric_columns, function(column) {
        isTRUE(all.equal(development[[column]], full_2025[[column]], tolerance = thesis_tolerance, check.attributes = FALSE))
      }, logical(1)))
      equal_key_and_counts <- isTRUE(all.equal(
        development[, .(Date, FuelId, observed_location_fuel_days, eligible_price_count)],
        full_2025[, .(Date, FuelId, observed_location_fuel_days, eligible_price_count)],
        check.attributes = FALSE
      ))
      stopifnot(equal_key_and_counts, equal_numeric)
      write.csv(data.frame(check = "full_2025_equals_development", status = "PASS", tolerance = thesis_tolerance),
                file.path(output_dir, "development_equivalence_check.csv"), row.names = FALSE)
    }
  }

  inputs <- c(result$input_path, "analysis/ACTIVE_DATASET.json", "analysis/events/fuel_market_events_v1.csv", "R/08_thesis_descriptive.R")
  write.csv(data.frame(path = inputs, md5 = thesis_md5(inputs)), file.path(output_dir, "input_code_manifest.csv"), row.names = FALSE)
  capture.output(sessionInfo(), file = file.path(output_dir, "sessionInfo.txt"))
  artifacts <- list.files(output_dir, full.names = TRUE, recursive = TRUE)
  if (scope == "full") {
  artifacts <- artifacts[basename(artifacts) != "output_manifest.csv"]
    artifacts <- c(artifacts, "outputs/tables/descriptive_data_overview_v1.csv", "outputs/tables/descriptive_data_overview_v1.tex",
                   list.files("outputs/figures", pattern = "(price_paths|reporting_coverage|price_dispersion)_full_v1[.](png|pdf)$", full.names = TRUE))
  }
  write.csv(data.frame(path = artifacts, md5 = thesis_md5(artifacts)), file.path(output_dir, "output_manifest.csv"), row.names = FALSE)
}

run_thesis_descriptives <- function(scope = c("dev_2025", "full"), export = TRUE) {
  scope <- match.arg(scope)
  pointer <- read_thesis_pointer()
  period <- if (scope == "dev_2025") as.Date(c("2025-01-01", "2025-12-31")) else as.Date(c("2019-01-01", "2026-07-27"))
  prices <- read_thesis_prices(scope, pointer)
  daily <- summarise_thesis_daily(prices, period)
  validate_thesis_inputs(prices, daily, period, scope)
  overview <- summarise_thesis_overview(prices, daily)
  geography_check <- check_thesis_geography(prices)
  stopifnot(all(geography_check$value == geography_check$expected))
  events <- read_thesis_events(period)
  plots <- make_thesis_plots(daily, events, if (scope == "full") "full" else "dev")
  result <- list(
    scope = scope,
    input_path = if (scope == "dev_2025") paste0(tools::file_path_sans_ext(pointer$development), ".csv") else pointer$prices,
    output_dir = file.path("outputs/descriptive_chapter_v1", scope),
    daily = daily, overview = overview, geography_check = geography_check,
    events = events, plots = plots
  )
  validate_thesis_plots(result)
  if (export) export_thesis_descriptives(result)
  result
}

show_thesis_price_paths <- function(result) print(result$plots$price_paths)
show_thesis_reporting_coverage <- function(result) print(result$plots$reporting_coverage)
show_thesis_price_dispersion <- function(result) print(result$plots$price_dispersion)


write_thesis_latex_table <- function(overview, path) {
  slash <- intToUtf8(92)
  newline <- paste0(slash, slash)
  rows <- vapply(seq_len(nrow(overview)), function(i) {
    row <- overview[i]
    paste(
      row$fuel, "&", row$first_observed_date, "&", row$last_observed_date, "&",
      format(row$distinct_research_locations, big.mark = ","), "&",
      format(row$observed_location_fuel_days, big.mark = ","), "&",
      format(row$nonmissing_price_observations, big.mark = ","), "&",
      format(row$missing_analysis_prices_present_rows, big.mark = ","), newline
    )
  }, character(1))
  writeLines(c(
    "% Generated by R/08_thesis_descriptive.R; do not edit manually.",
    paste0(slash, "begin{tabular}{lrrrrrr}"), paste0(slash, "hline"),
    paste("Fuel & First date & Last date & Location proxies & Observed rows & Eligible prices & Missing prices", newline),
    paste0(slash, "hline"), rows, paste0(slash, "hline"), paste0(slash, "end{tabular}")
  ), path)
}

load_thesis_descriptive_cache <- function(scope = c("dev_2025", "full")) {
  scope <- match.arg(scope)
  output_dir <- file.path("outputs/descriptive_chapter_v1", scope)
  daily_path <- file.path(output_dir, "daily_four_fuel_summary.csv")
  overview_path <- file.path(output_dir, "four_fuel_overview.csv")
  geography_path <- file.path(output_dir, "geography_check.csv")
  events_path <- file.path(output_dir, "selected_events.csv")
  stopifnot(file.exists(daily_path), file.exists(overview_path), file.exists(geography_path), file.exists(events_path))
  daily <- data.table::fread(daily_path)
  daily[, Date := as.Date(Date)]
  overview <- data.table::fread(overview_path)
  geography_check <- data.table::fread(geography_path)
  events <- data.table::fread(events_path)
  events[, event_date := as.Date(event_date)]
  result <- list(
    scope = scope,
    input_path = NA_character_,
    output_dir = output_dir,
    daily = daily,
    overview = overview,
    geography_check = geography_check,
    events = events,
    plots = make_thesis_plots(daily, events, if (scope == "full") "full" else "dev")
  )
  validate_thesis_plots(result)
  result
}
