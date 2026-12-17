## Shared plotting theme and colours ##
# Source this file at the top of every page:
#   source("R/plot-theme.R"); set_plot_theme()
# so every figure shares the look of the Sleepy Lizard Project website
# (https://iamtaylornotyou.github.io/Sleeping-Lizard-Project/).

# Palette of the project website (the :root variables of its index.html).
# styles.css and theme.scss use the same values.
slp <- c(
  night        = "#1a1f2e",
  canopy       = "#2d4a2d",
  canopy_mid   = "#4a7a4a",
  canopy_light = "#8ab88a",
  canopy_pale  = "#d4e8d4",
  bark         = "#4a3728",
  sand         = "#f5f0e8",
  warm_white   = "#faf8f4",
  text         = "#1e1a16",
  text_muted   = "#6a5c50",
  accent       = "#c47a2a", # orange: absences, "no anoles"
  grid         = "#e8e0cc"
)

# Survey status of a site (maps, tables)
status_colors <- c(
  "Anoles found"            = slp[["canopy_mid"]],
  "Surveyed, no anoles yet" = slp[["accent"]],
  "No data yet"             = "#b9b2a6"
)

# Latitude runs from pale canopy (south) to dark canopy (north)
scale_colour_lat <- function(...) {
  ggplot2::scale_colour_gradientn(
    colours = c(slp[["canopy_light"]], slp[["canopy_mid"]], slp[["canopy"]], slp[["night"]]),
    name = "Site latitude (°N)", ...
  )
}
scale_fill_lat <- function(...) {
  ggplot2::scale_fill_gradientn(
    colours = c(slp[["canopy_light"]], slp[["canopy_mid"]], slp[["canopy"]], slp[["night"]]),
    name = "Site latitude (°N)", ...
  )
}

# Fonts: DM Sans as on the project website. Downloaded once from Google Fonts;
# if that fails (offline), figures fall back to the default sans-serif font.
plot_font <- local({
  ok <- tryCatch({
    if (!"DM Sans" %in% sysfonts::font_families()) sysfonts::font_add_google("DM Sans", "DM Sans")
    TRUE
  }, error = function(e) FALSE)
  if (ok) {
    showtext::showtext_auto()
    showtext::showtext_opts(dpi = 350)
    "DM Sans"
  } else "sans"
})

theme_slp <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size, base_family = plot_font) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = slp[["warm_white"]], colour = NA),
      panel.background = ggplot2::element_rect(fill = slp[["warm_white"]], colour = NA),
      panel.grid.major = ggplot2::element_line(colour = slp[["grid"]], linewidth = 0.35),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(colour = slp[["text_muted"]], linewidth = 0.35),
      axis.ticks = ggplot2::element_line(colour = slp[["text_muted"]], linewidth = 0.35),
      axis.text = ggplot2::element_text(colour = slp[["text_muted"]]),
      axis.title = ggplot2::element_text(colour = slp[["text"]]),
      legend.title = ggplot2::element_text(colour = slp[["text"]], size = ggplot2::rel(0.9)),
      legend.text = ggplot2::element_text(colour = slp[["text_muted"]], size = ggplot2::rel(0.85)),
      plot.title = ggplot2::element_text(colour = slp[["bark"]], face = "bold"),
      plot.subtitle = ggplot2::element_text(colour = slp[["text_muted"]], size = ggplot2::rel(0.85)),
      strip.text = ggplot2::element_text(colour = slp[["bark"]], face = "bold", hjust = 0),
      plot.title.position = "plot"
    )
}

set_plot_theme <- function(base_size = 11) {
  ggplot2::theme_set(theme_slp(base_size = base_size))
  invisible(NULL)
}

# Save a figure to a file (PNG or PDF) with the fonts at the right size.
# showtext draws text for a given resolution: it must match the device's
# (350 dpi for PNG, as on the website; 72 for PDF, which is vector).
save_figure <- function(plot, file, width, height) {
  is_pdf <- grepl("\\.pdf$", file)
  old <- showtext::showtext_opts()$dpi
  showtext::showtext_opts(dpi = if (is_pdf) 72 else 350)
  on.exit(showtext::showtext_opts(dpi = old))
  if (is_pdf) {
    ggplot2::ggsave(file, plot, width = width, height = height, device = grDevices::cairo_pdf,
                    bg = slp[["warm_white"]])
  } else {
    ggplot2::ggsave(file, plot, width = width, height = height, dpi = 350, bg = slp[["warm_white"]])
  }
  invisible(file)
}
