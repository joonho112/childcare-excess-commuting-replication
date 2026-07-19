# =============================================================================
# fct_viz.R -- publication graphics helpers (analysis-grade figures)
# =============================================================================
#
# Purpose : The colour-vision-safe palette, ggplot theme, and dual-format
#           (PNG + PDF) saver used by scripts/05-1_make_figures.R to produce the
#           analysis-grade figures F1-F7. The manuscript's final publication
#           artwork (Figures 1-6) is built separately by exhibits/, which
#           carries its own publication theme; this file backs the in-repo
#           analysis figures.
#
# Paper   : Lee (2026); figures.
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
#
# Contents:
#   P03_COLORS              named Okabe-Ito-based palette (CVD-safe)
#   p03_theme()             shared minimal ggplot theme
#   save_publication_plot() write F1-F7 as PNG (ragg) + PDF (Helvetica)
#   percent1()              format a proportion as a 1-dp percentage string
# =============================================================================

# Colour-vision-deficiency-safe palette with named roles ---------------------
P03_COLORS <- c(
  blue = "#0072B2",
  orange = "#E69F00",
  green = "#009E73",
  vermillion = "#D55E00",
  purple = "#7B3294",
  sky = "#56B4E9",
  charcoal = "#2F2F2F",
  grey = "#777777",
  light_grey = "#E6E6E6"
)

#' Shared minimal theme for the analysis figures.
#' @param base_size Base font size in points.
#' @return A ggplot2 theme object.
p03_theme <- function(base_size = 10.5) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "sans") +
    ggplot2::theme(
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 2),
      plot.subtitle = ggplot2::element_text(
        size = base_size, colour = P03_COLORS[["charcoal"]],
        margin = ggplot2::margin(b = 8)
      ),
      plot.caption = ggplot2::element_text(
        size = base_size - 1.5, colour = P03_COLORS[["grey"]], hjust = 0,
        margin = ggplot2::margin(t = 9)
      ),
      axis.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(face = "bold"),
      legend.key.width = grid::unit(1.4, "lines"),
      strip.text = ggplot2::element_text(face = "bold"),
      plot.margin = ggplot2::margin(10, 13, 10, 10)
    )
}

#' Save an analysis figure F1-F7 as PNG + PDF.
#'
#' The `figure_id` is validated against the F1..F7 slot names so a mislabelled
#' figure fails loudly rather than overwriting the wrong file. PNG is written
#' through ragg (600-dpi-capable); PDF embeds Helvetica for portable vector art.
#'
#' @param plot A ggplot/patchwork object.
#' @param figure_id One of "F1".."F7".
#' @param width,height Size in inches.
#' @param dpi Raster resolution for the PNG.
#' @return Named character vector c(png=..., pdf=...), invisibly.
save_publication_plot <- function(plot, figure_id, width, height,
                                  dpi = 300) {
  if (!grepl("^F[1-7]$", figure_id)) {
    stop("figure_id must be F1 through F7.", call. = FALSE)
  }
  directory <- p03_path("outputs", "figures")
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  png_path <- file.path(directory, paste0(figure_id, ".png"))
  pdf_path <- file.path(directory, paste0(figure_id, ".pdf"))
  ggplot2::ggsave(
    png_path, plot = plot, width = width, height = height, units = "in",
    dpi = dpi, device = ragg::agg_png, background = "white"
  )
  ggplot2::ggsave(
    pdf_path, plot = plot, width = width, height = height, units = "in",
    device = function(filename, ...) {
      grDevices::pdf(filename, ..., family = "Helvetica", useDingbats = FALSE)
    }, bg = "white"
  )
  invisible(c(png = png_path, pdf = pdf_path))
}

#' Format a proportion (0-1) as a one-decimal percentage string.
#' @param x Numeric proportion.
#' @return Character like "59.8%".
percent1 <- function(x) sprintf("%.1f%%", 100 * x)
