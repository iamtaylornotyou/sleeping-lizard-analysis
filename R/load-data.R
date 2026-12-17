## Load one processed snapshot ##
# The analysis pages read data/current/ (the latest export). Each update page
# reads its own data/snapshots/<date>/, so an old update never changes when
# new data arrive.

load_snapshot <- function(dir = "data/current") {
  sites <- readRDS(file.path(dir, "site_summary.rds"))
  nights <- readRDS(file.path(dir, "survey_nights.rds")) |>
    dplyr::left_join(dplyr::select(sites, site, state, lat, lon), by = "site")
  rows <- readRDS(file.path(dir, "survey_rows.rds")) |>
    dplyr::left_join(dplyr::select(sites, site, state, lat, lon), by = "site")
  list(
    rows = rows,
    nights = nights,
    sites = sites,
    stats = readRDS(file.path(dir, "stats.rds")),
    log = readRDS(file.path(dir, "processing_log.rds"))
  )
}

# Survey nights that can be used in per-night analyses (GA-GSU excluded, see
# the Data processing page), with `day` = days since the first such night.
analysis_nights <- function(d) {
  d$nights |>
    dplyr::filter(night_linkable) |>
    dplyr::mutate(
      day = as.numeric(date - min(date)),
      week = day / 7,
      present_num = as.integer(present),
      lat_c = lat - 32,      # centred latitude (°N - 32)
      temp_c = end_temp - 20 # centred night temperature (°C - 20)
    )
}

# One row per anole with a perch height
analysis_anoles <- function(d) {
  d$rows |>
    dplyr::filter(is_anole, !is.na(height_cm)) |>
    dplyr::mutate(lat_c = lat - 32, temp_c = end_temp - 20)
}

# Small formatting helpers for inline numbers
fmt_n <- function(x) format(x, big.mark = ",")
fmt_date <- function(x) format(x, "%B %-d")
fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", paste("=", formatC(p, format = "f", digits = 3)))

# Plain-language verdict for one row of a model table (see R/models.R):
# "clear" only when the 95% confidence interval excludes no effect
# (1 for ratios, 0 for differences). Used so that the text of a page always
# agrees with its numbers when the data are updated.
describe_effect <- function(row, down = "a decrease", up = "an increase") {
  null <- if (grepl("ratio", row$effect_scale)) 1 else 0
  if (row$effect_lo > null) paste("a clear", up)
  else if (row$effect_hi < null) paste("a clear", down)
  else paste("no clear", down, "or", up)
}

# Format a confidence interval with `digits` decimals, adding decimals while a
# bound would round onto the "no effect" value (1 for ratios, 0 for cm), so a
# clear effect never looks like it touches no effect (e.g. 0.996 -> "0.996", not "1.00")
fmt_ci <- function(lo, hi, digits = 2, null = 1, sep = "–") {
  d <- digits
  while (d < 4 && (round(lo, d) == null || round(hi, d) == null)) d <- d + 1
  paste0(formatC(lo, format = "f", digits = d), sep, formatC(hi, format = "f", digits = d))
}
