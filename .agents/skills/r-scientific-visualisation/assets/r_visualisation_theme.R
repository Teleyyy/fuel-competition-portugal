# r_visualisation_theme.R
# Canonical visual design system for the r-scientific-visualisation skill.

# ---- Project tokens ----------------------------------------------------------

viz_colors <- c(
  ink        = "#22313F",
  navy       = "#17324D",
  blue       = "#0072B2",
  sky        = "#56B4E9",
  light_blue = "#B9D6EA",
  orange     = "#E69F00",
  vermillion = "#D55E00",
  teal       = "#009E73",
  purple     = "#CC79A7",
  steel      = "#8293A3",
  grid       = "#DDE4EA",
  wash       = "#F4F7FA",
  paper      = "#FFFFFF"
)

# Distinct categories: intentionally based on established CVD-conscious hues.
viz_categorical <- c(
  blue       = viz_colors[["blue"]],
  orange     = viz_colors[["orange"]],
  teal       = viz_colors[["teal"]],
  sky        = viz_colors[["sky"]],
  vermillion = viz_colors[["vermillion"]],
  purple     = viz_colors[["purple"]]
)

viz_font_family <- function() {
  preferred <- getOption("viz.font_family", "Source Sans 3")

  if (identical(preferred, "sans")) return("sans")
  if (requireNamespace("systemfonts", quietly = TRUE)) {
    available <- try(systemfonts::system_fonts()$family, silent = TRUE)
    if (!inherits(available, "try-error") &&
        tolower(preferred) %in% tolower(available)) return(preferred)
  }

  "sans"
}

# ---- ggplot2 theme ------------------------------------------------------------

theme_research <- function(
  mode = c("report", "paper"),
  base_size = NULL,
  base_family = viz_font_family(),
  grid = TRUE,
  legend = c("bottom", "top", "none", "right", "left")
) {
  mode <- match.arg(mode)
  legend <- match.arg(legend)

  if (is.null(base_size)) {
    base_size <- if (mode == "paper") 9.5 else 11
  }

  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(
        fill = viz_colors[["paper"]], colour = NA
      ),
      panel.background = ggplot2::element_rect(
        fill = viz_colors[["paper"]], colour = NA
      ),

      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = if (isTRUE(grid)) {
        ggplot2::element_line(
          colour = viz_colors[["grid"]],
          linewidth = 0.35
        )
      } else {
        ggplot2::element_blank()
      },

      axis.title = ggplot2::element_text(
        colour = viz_colors[["ink"]],
        size = ggplot2::rel(0.95)
      ),
      axis.text = ggplot2::element_text(
        colour = viz_colors[["ink"]],
        size = ggplot2::rel(0.88)
      ),
      axis.ticks = ggplot2::element_blank(),

      plot.title = ggplot2::element_text(
        colour = viz_colors[["navy"]],
        face = "bold",
        size = if (mode == "paper") ggplot2::rel(1.12) else ggplot2::rel(1.28),
        hjust = 0,
        margin = ggplot2::margin(b = 4)
      ),
      plot.subtitle = ggplot2::element_text(
        colour = viz_colors[["steel"]],
        size = ggplot2::rel(0.95),
        lineheight = 1.08,
        hjust = 0,
        margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        colour = viz_colors[["steel"]],
        size = ggplot2::rel(0.78),
        lineheight = 1.05,
        hjust = 0,
        margin = ggplot2::margin(t = 8)
      ),

      strip.background = ggplot2::element_rect(
        fill = viz_colors[["wash"]],
        colour = NA
      ),
      strip.text = ggplot2::element_text(
        colour = viz_colors[["navy"]],
        face = "bold",
        size = ggplot2::rel(0.9),
        margin = ggplot2::margin(4, 6, 4, 6)
      ),

      legend.position = legend,
      legend.title = ggplot2::element_text(
        colour = viz_colors[["ink"]],
        face = "bold",
        size = ggplot2::rel(0.86)
      ),
      legend.text = ggplot2::element_text(
        colour = viz_colors[["ink"]],
        size = ggplot2::rel(0.84)
      ),
      legend.key = ggplot2::element_blank(),

      plot.margin = ggplot2::margin(10, 14, 10, 10)
    )
}

# ---- Scales ------------------------------------------------------------------

scale_colour_research <- function(..., values = unname(viz_categorical)) {
  ggplot2::scale_colour_manual(values = values, ...)
}

scale_fill_research <- function(..., values = unname(viz_categorical)) {
  ggplot2::scale_fill_manual(values = values, ...)
}

scale_colour_focus <- function(
  ...,
  context = viz_colors[["steel"]],
  focal = viz_colors[["orange"]]
) {
  ggplot2::scale_colour_manual(
    values = c(context = context, focal = focal),
    ...
  )
}

scale_fill_focus <- function(
  ...,
  context = viz_colors[["light_blue"]],
  focal = viz_colors[["orange"]]
) {
  ggplot2::scale_fill_manual(
    values = c(context = context, focal = focal),
    ...
  )
}

# Continuous scientific palettes. Requires scico.
scale_colour_scientific <- function(..., palette = "oslo", direction = 1) {
  if (!requireNamespace("scico", quietly = TRUE)) {
    stop("Package 'scico' is required for scale_colour_scientific().")
  }
  scico::scale_colour_scico(..., palette = palette, direction = direction)
}

scale_fill_scientific <- function(..., palette = "oslo", direction = 1) {
  if (!requireNamespace("scico", quietly = TRUE)) {
    stop("Package 'scico' is required for scale_fill_scientific().")
  }
  scico::scale_fill_scico(..., palette = palette, direction = direction)
}

scale_colour_diverging <- function(..., palette = "vik", midpoint = 0) {
  if (!requireNamespace("scico", quietly = TRUE)) {
    stop("Package 'scico' is required for scale_colour_diverging().")
  }
  scico::scale_colour_scico(
    ...,
    palette = palette,
    midpoint = midpoint
  )
}

scale_fill_diverging <- function(..., palette = "vik", midpoint = 0) {
  if (!requireNamespace("scico", quietly = TRUE)) {
    stop("Package 'scico' is required for scale_fill_diverging().")
  }
  scico::scale_fill_scico(
    ...,
    palette = palette,
    midpoint = midpoint
  )
}

# ---- Number formatters -------------------------------------------------------

fmt_pct <- function(accuracy = 0.1, scale = 100, suffix = "%") {
  scales::label_number(
    accuracy = accuracy,
    scale = scale,
    suffix = suffix
  )
}

fmt_num <- function(accuracy = 0.1, big.mark = " ", decimal.mark = ".") {
  scales::label_number(
    accuracy = accuracy,
    big.mark = big.mark,
    decimal.mark = decimal.mark
  )
}

fmt_compact <- function(accuracy = 0.1) {
  scales::label_number(
    accuracy = accuracy,
    scale_cut = scales::cut_short_scale()
  )
}

# ---- Common analytical helpers ----------------------------------------------

add_zero_reference <- function(
  orientation = c("horizontal", "vertical"),
  colour = viz_colors[["steel"]],
  linewidth = 0.45,
  linetype = "solid"
) {
  orientation <- match.arg(orientation)

  if (orientation == "horizontal") {
    ggplot2::geom_hline(
      yintercept = 0,
      colour = colour,
      linewidth = linewidth,
      linetype = linetype
    )
  } else {
    ggplot2::geom_vline(
      xintercept = 0,
      colour = colour,
      linewidth = linewidth,
      linetype = linetype
    )
  }
}

add_benchmark <- function(
  value,
  orientation = c("horizontal", "vertical"),
  label = NULL,
  colour = viz_colors[["steel"]],
  linewidth = 0.45,
  linetype = "dashed"
) {
  orientation <- match.arg(orientation)

  line <- if (orientation == "horizontal") {
    ggplot2::geom_hline(
      yintercept = value,
      colour = colour,
      linewidth = linewidth,
      linetype = linetype
    )
  } else {
    ggplot2::geom_vline(
      xintercept = value,
      colour = colour,
      linewidth = linewidth,
      linetype = linetype
    )
  }

  if (is.null(label)) {
    return(line)
  }

  # Return a list so it can be added to a ggplot with `+`.
  if (orientation == "horizontal") {
    list(
      line,
      ggplot2::annotate(
        "text",
        x = Inf, y = value,
        label = label,
        hjust = 1.05, vjust = -0.5,
        colour = colour,
        family = viz_font_family(),
        size = 3
      )
    )
  } else {
    list(
      line,
      ggplot2::annotate(
        "text",
        x = value, y = Inf,
        label = label,
        hjust = -0.05, vjust = 1.2,
        angle = 90,
        colour = colour,
        family = viz_font_family(),
        size = 3
      )
    )
  }
}

# ---- Export ------------------------------------------------------------------

save_research_plot <- function(
  plot,
  filename,
  width_mm = 170,
  height_mm = 105,
  dpi = 450,
  bg = viz_colors[["paper"]]
) {
  ext <- tolower(tools::file_ext(filename))

  if (ext == "pdf" && !capabilities("cairo"))
    stop("PDF export requires Cairo for verified font handling; choose another verified device explicitly.")
  device <- if (ext == "pdf") grDevices::cairo_pdf else NULL
  if (ext %in% c("png", "tif", "tiff", "jpg", "jpeg") &&
      requireNamespace("ragg", quietly = TRUE)) {
    device <- switch(
      ext,
      png = ragg::agg_png,
      tif = ragg::agg_tiff,
      tiff = ragg::agg_tiff,
      jpg = ragg::agg_jpeg,
      jpeg = ragg::agg_jpeg
    )
  }

  ggplot2::ggsave(
    filename = filename,
    plot = plot,
    width = width_mm,
    height = height_mm,
    units = "mm",
    dpi = dpi,
    bg = bg,
    device = device
  )

  invisible(filename)
}

# ---- Optional gt styling -----------------------------------------------------

style_gt_research <- function(tbl, mode = c("report", "paper")) {
  mode <- match.arg(mode)

  if (!requireNamespace("gt", quietly = TRUE)) {
    stop("Package 'gt' is required for style_gt_research().")
  }

  header_fill <- if (mode == "report") viz_colors[["wash"]] else viz_colors[["paper"]]

  tbl |>
    gt::opt_table_font(
      font = list(viz_font_family(), gt::default_fonts())
    ) |>
    gt::tab_options(
      table.background.color = viz_colors[["paper"]],
      table.font.color = viz_colors[["ink"]],
      table.border.top.color = viz_colors[["navy"]],
      table.border.top.width = gt::px(2),
      table.border.bottom.color = viz_colors[["navy"]],
      table.border.bottom.width = gt::px(1),
      column_labels.background.color = header_fill,
      column_labels.font.weight = "600",
      column_labels.border.top.color = viz_colors[["navy"]],
      column_labels.border.bottom.color = viz_colors[["grid"]],
      data_row.padding = gt::px(if (mode == "paper") 4 else 6),
      source_notes.font.size = gt::px(10)
    ) |>
    gt::tab_style(
      style = gt::cell_text(color = viz_colors[["navy"]]),
      locations = gt::cells_column_labels()
    )
}
