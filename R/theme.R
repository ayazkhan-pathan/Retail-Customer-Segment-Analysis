# One look for every figure: light surface, one sans-serif family, an orange
# accent for the story and grey for context. Figures are drawn 1,760 px wide
# at 200 dpi so that text stays at least 12 px when GitHub shows them at 880 px.

PAL <- list(
  surface = "#fcfcfb",
  ink = "#0b0b0b",
  ink2 = "#52514e",
  muted = "#898781",
  grid = "#e1e0d9",
  baseline = "#c3c2b7",
  context = "#c3c2b7",
  accent = "#eb6834"
)

FONT_FAMILY <- "Helvetica Neue"
FIG_WIDTH_PX <- 1760
FIG_DPI <- 200

# ggplot2 text sizes are in mm; this converts points.
pt <- function(points) points / ggplot2::.pt

dollars <- function(x, digits = 0) {
  paste0("$", formatC(x, format = "f", digits = digits, big.mark = ","))
}

dollars_k <- function(x) paste0("$", formatC(round(x / 1000), format = "d", big.mark = ","), "k")

pct <- function(x, digits = 1) paste0(formatC(100 * x, format = "f", digits = digits), "%")

# +23% / -56% with a true minus sign.
signed_pct <- function(x, digits = 0) {
  s <- formatC(abs(100 * x), format = "f", digits = digits)
  zero <- s == formatC(0, format = "f", digits = digits)
  paste0(ifelse(zero, "", ifelse(x > 0, "+", "−")), s, "%")
}

comma <- function(x, digits = 0) formatC(x, format = "f", digits = digits, big.mark = ",")

theme_report <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size, base_family = FONT_FAMILY) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = PAL$surface, colour = NA),
      panel.background = ggplot2::element_rect(fill = PAL$surface, colour = NA),
      panel.grid.major = ggplot2::element_line(colour = PAL$grid, linewidth = 0.35),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(
        size = 16, face = "bold", colour = PAL$ink, margin = ggplot2::margin(b = 5)
      ),
      plot.subtitle = ggplot2::element_text(
        size = 11, colour = PAL$ink2, lineheight = 1.2, margin = ggplot2::margin(b = 14)
      ),
      plot.caption = ggplot2::element_text(
        size = 9.5, colour = PAL$ink2, hjust = 0, margin = ggplot2::margin(t = 12)
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      axis.text = ggplot2::element_text(size = 10, colour = PAL$ink2),
      axis.title = ggplot2::element_text(size = 10, colour = PAL$ink2),
      strip.text = ggplot2::element_text(size = 11, face = "bold", colour = PAL$ink, hjust = 0),
      legend.position = "none",
      plot.margin = ggplot2::margin(18, 24, 14, 18)
    )
}

# Write a ggplot (or patchwork) to PNG at 1,760 px wide.
save_figure <- function(plot, path, height_px, width_px = FIG_WIDTH_PX) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ragg::agg_png(path, width = width_px, height = height_px, units = "px",
                res = FIG_DPI, background = PAL$surface)
  on.exit(grDevices::dev.off())
  print(plot)
  invisible(path)
}
