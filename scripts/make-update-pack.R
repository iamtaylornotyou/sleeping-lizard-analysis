## Build the PDF figure pack of a collaborator update ##
#
# Draws the main figures from one snapshot with the same functions used on the
# website (R/figures.R) and saves them as PDFs in updates/<update-date>/figures/.
# The update page links to them, so collaborators can download and share them.
#
# Usage (from the project root):
#   Rscript scripts/make-update-pack.R <snapshot-date> <update-date>
# e.g. Rscript scripts/make-update-pack.R 2026-11-11 2026-11-12

source("R/setup.R")

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2) stop("Usage: Rscript scripts/make-update-pack.R <snapshot-date> <update-date>")
snapshot_dir <- file.path("data", "snapshots", args[1])
out_dir <- file.path("updates", args[2], "figures")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

d <- load_snapshot(snapshot_dir)
nights <- analysis_nights(d)
anoles <- analysis_anoles(d)
temperature <- suppressWarnings(fit_temperature_models(nights))
perch <- fit_perch_models(anoles)

# Figure title and subtitle, so each PDF makes sense on its own
titled <- function(plot, title, subtitle) {
  cowplot::plot_grid(
    cowplot::ggdraw() +
      cowplot::draw_label(title, fontfamily = plot_font, fontface = "bold", colour = slp[["bark"]],
                          x = 0.01, hjust = 0, size = 15) +
      theme(plot.background = element_rect(fill = slp[["warm_white"]], colour = NA)),
    cowplot::ggdraw() +
      cowplot::draw_label(subtitle, fontfamily = plot_font, colour = slp[["text_muted"]],
                          x = 0.01, hjust = 0, size = 10) +
      theme(plot.background = element_rect(fill = slp[["warm_white"]], colour = NA)),
    plot,
    ncol = 1, rel_heights = c(0.07, 0.05, 1)
  ) +
    theme(plot.background = element_rect(fill = slp[["warm_white"]], colour = NA))
}
through <- paste("Data through", format(d$stats$last_night, "%B %-d, %Y"))

figures <- list(
  list("01_site_map.pdf", fig_site_map(d$sites), 10, 8.3,
       "Sleepy Lizard Project sites",
       paste0(through, ". Point size = anoles recorded.")),
  list("02_survey_nights_by_latitude.pdf", fig_nights_by_latitude(d$nights), 11, 5.6,
       "Survey nights by date and latitude",
       paste0(through, ". Open circles = nights with no anoles. GA-GSU not shown (nights cannot be separated).")),
  list("03_through_the_season.pdf", fig_season(nights), 11, 5,
       "Presence and counts through the season",
       paste0(through, ". Left: % of nights with anoles per week. Right: anoles per night, one line per site.")),
  list("04_site_by_site.pdf", fig_site_timeseries(d$nights), 11, 9,
       "Anoles per survey night at each site",
       paste0(through, ". North (top left) to south. Open circles = nights with no anoles.")),
  list("05_night_temperature.pdf", fig_temperature(temperature), 11, 5,
       "Anoles and night temperature",
       paste0(through, ". One point per night. Lines: pooled logistic / negative binomial fits.")),
  list("06_perch_height.pdf", fig_perch_models(anoles, perch), 11, 5,
       "Perch height by latitude and night temperature",
       paste0(through, ". Lines: models with a random intercept per site."))
)

for (f in figures) {
  save_figure(titled(f[[2]], f[[5]], f[[6]]), file.path(out_dir, f[[1]]), f[[3]], f[[4]])
  message("Saved ", file.path(out_dir, f[[1]]))
}
