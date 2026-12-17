## Figures ##
# One function per figure. Each takes processed data (see R/load-data.R) and
# returns a ggplot, so the same figure appears on the website and in the PDF
# figure pack of each update (scripts/make-update-pack.R).
# Needs: ggplot2, dplyr, R/plot-theme.R, R/models.R

library(ggplot2)

# Two panels side by side with aligned axes
side_by_side <- function(left, right, widths = c(1, 1.2)) {
  cowplot::plot_grid(left, right, nrow = 1, rel_widths = widths, align = "h", axis = "tb") +
    theme(plot.background = element_rect(fill = slp[["warm_white"]], colour = NA))
}

date_axis <- function() scale_x_date(date_breaks = "2 weeks", date_labels = "%b %d")

# ---- Map of registered sites and their survey status -------------------------
fig_site_map <- function(sites) {
  states <- sf::st_as_sf(maps::map("state", plot = FALSE, fill = TRUE))
  # sites sharing a location are nudged apart so every point shows
  pts <- sites |>
    dplyr::mutate(
      lon = lon + dplyr::case_when(site == "GA-KSU" ~ -0.35, site == "FL-cox" ~ -0.35, TRUE ~ 0),
      lat = lat + dplyr::case_when(site == "FL-lynn" ~ 0.30, TRUE ~ 0)
    )
  ggplot() +
    geom_sf(data = states, fill = slp[["sand"]], colour = slp[["grid"]], linewidth = 0.4) +
    # sites with anoles: size = anoles recorded; other sites: one fixed size
    geom_point(
      data = dplyr::filter(pts, anoles > 0), aes(lon, lat, fill = status, size = anoles),
      shape = 21, colour = slp[["night"]], stroke = 0.4, alpha = 0.9
    ) +
    geom_point(
      data = dplyr::filter(pts, anoles == 0), aes(lon, lat, fill = status),
      shape = 21, colour = slp[["night"]], stroke = 0.4, size = 2.2
    ) +
    ggrepel::geom_text_repel(
      data = pts, aes(lon, lat, label = site), size = 2.4, family = plot_font,
      colour = slp[["text"]], segment.colour = slp[["text_muted"]], segment.size = 0.25,
      min.segment.length = 0, box.padding = 0.35, max.overlaps = Inf, seed = 7
    ) +
    scale_fill_manual(values = status_colors, name = NULL, drop = FALSE) +
    scale_size_area(max_size = 9, breaks = c(1, 25, 50, 100), name = "Anoles recorded") +
    coord_sf(xlim = c(-100, -75.5), ylim = c(24.3, 37.3), expand = FALSE) +
    guides(fill = guide_legend(override.aes = list(size = 4), order = 1)) +
    labs(x = NULL, y = NULL) +
    theme(
      panel.grid.major = element_blank(), axis.text = element_blank(),
      axis.line = element_blank(), axis.ticks = element_blank(),
      legend.position = "bottom", legend.box = "vertical", legend.spacing.y = unit(2, "pt")
    )
}

# ---- Effort: survey nights and anoles per site --------------------------------
fig_effort <- function(sites) {
  d <- sites |>
    dplyr::filter(nights > 0) |>
    dplyr::mutate(site = forcats::fct_reorder(site, lat)) |>
    dplyr::select(site, status, `Survey nights` = nights, `Anoles recorded` = anoles) |>
    tidyr::pivot_longer(c(`Survey nights`, `Anoles recorded`), names_to = "measure") |>
    dplyr::mutate(measure = factor(measure, c("Survey nights", "Anoles recorded")))
  ggplot(d, aes(value, site)) +
    geom_col(aes(fill = measure), width = 0.7, show.legend = FALSE) +
    geom_text(aes(label = value), hjust = -0.25, size = 2.6, colour = slp[["text_muted"]], family = plot_font) +
    facet_wrap(~measure, scales = "free_x") +
    scale_fill_manual(values = c(slp[["accent"]], slp[["canopy_mid"]])) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.18))) +
    labs(x = NULL, y = "Site (south to north)") +
    theme(panel.grid.major.y = element_blank(), axis.line.y = element_blank())
}

# ---- Every survey night, by date and latitude ---------------------------------
fig_nights_by_latitude <- function(nights) {
  d <- dplyr::filter(nights, night_linkable)
  ggplot(d, aes(date, lat)) +
    geom_point(
      data = dplyr::filter(d, anoles == 0), aes(shape = "No anoles found"),
      colour = slp[["accent"]], size = 2.6, stroke = 0.9
    ) +
    geom_point(
      data = dplyr::filter(d, anoles > 0), aes(fill = anoles),
      shape = 21, colour = slp[["night"]], size = 2.6, stroke = 0.3
    ) +
    scale_shape_manual(values = c("No anoles found" = 1), name = NULL) +
    scale_fill_gradientn(
      colours = c(slp[["canopy_pale"]], slp[["canopy_light"]], slp[["canopy_mid"]], slp[["canopy"]]),
      name = "Anoles counted", trans = "sqrt"
    ) +
    scale_y_continuous(labels = \(x) paste0(x, "°N")) +
    date_axis() +
    guides(fill = guide_colourbar(order = 1), shape = guide_legend(order = 2)) +
    labs(x = NULL, y = "Site latitude")
}

# ---- Anoles per night through time, one panel per site -------------------------
fig_site_timeseries <- function(nights) {
  d <- nights |>
    dplyr::filter(night_linkable) |>
    dplyr::group_by(site) |>
    dplyr::filter(dplyr::n() >= 2) |>
    dplyr::ungroup() |>
    dplyr::mutate(site = forcats::fct_reorder(site, -lat))
  ggplot(d, aes(date, anoles)) +
    geom_line(aes(colour = lat), linewidth = 0.7) +
    geom_point(data = dplyr::filter(d, present), aes(colour = lat), size = 1.6) +
    geom_point(data = dplyr::filter(d, !present), shape = 21, fill = slp[["warm_white"]],
               colour = slp[["accent"]], size = 1.8, stroke = 0.9) +
    facet_wrap(~site, scales = "free_y", ncol = 4) +
    scale_colour_lat(guide = "none") +
    # whole-number axis; panels where no anole was ever found still show 0 to 1
    scale_y_continuous(breaks = \(x) unique(floor(pretty(x))), expand = expansion(mult = c(0.02, 0.15))) +
    expand_limits(y = c(0, 1)) +
    date_axis() +
    labs(x = NULL, y = "Anoles per survey night") +
    theme(panel.spacing = unit(10, "pt"), axis.text = element_text(size = 7))
}

# ---- Presence and counts through the season ---------------------------------
# Left: share of survey nights with at least one anole, week by week (weeks
# start on Sunday), with the number of nights above each bar. Right: anoles
# counted on each night, one line per site. The models that test for a
# seasonal trend are in R/models.R; this figure shows the raw data.
fig_season <- function(nights) {
  weekly <- nights |>
    dplyr::mutate(week_start = lubridate::floor_date(date, "week", week_start = 7)) |>
    dplyr::group_by(week_start) |>
    dplyr::summarise(nights = dplyr::n(), pct = 100 * mean(present), .groups = "drop")
  left <- ggplot(weekly, aes(week_start + 3, pct)) +
    geom_col(fill = slp[["canopy_mid"]], width = 5.5) +
    geom_text(aes(label = nights), vjust = -0.5, size = 2.5,
              colour = slp[["text_muted"]], family = plot_font) +
    scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25), expand = expansion(0)) +
    date_axis() +
    labs(x = "Week", y = "% of nights with anoles", title = "Presence, week by week",
         subtitle = "Number of survey nights above each bar")
  right <- ggplot(nights, aes(date, anoles, group = site, colour = lat)) +
    geom_line(linewidth = 0.5, alpha = 0.8) +
    geom_point(size = 1.3) +
    scale_colour_lat() +
    scale_y_sqrt(breaks = c(0, 1, 5, 10, 20, 40)) +
    date_axis() +
    labs(x = NULL, y = "Anoles counted (square-root scale)", title = "Counts, each line one site")
  side_by_side(left, right, widths = c(1, 1.3))
}

# ---- Night temperature vs presence and counts ---------------------------------
# The curves are simple pooled fits that describe the overall pattern on the
# scale of the data (logistic for presence, negative binomial for counts).
# The site-aware estimates, which also account for latitude, are in the
# model tables on the Temperature page.
fig_temperature <- function(models) {
  d <- models$data
  grid <- tibble::tibble(end_temp = seq(min(d$end_temp), max(d$end_temp), length.out = 100))
  pres <- fitted_curve(models$presence_glm, grid)
  cnt <- fitted_curve(models$count_nb, grid)
  band <- function(curve) list(
    geom_ribbon(data = curve, aes(end_temp, ymin = lo, ymax = hi), inherit.aes = FALSE,
                fill = slp[["bark"]], alpha = 0.12),
    geom_line(data = curve, aes(end_temp, fit), inherit.aes = FALSE, colour = slp[["bark"]], linewidth = 0.9)
  )
  set.seed(3)
  left <- ggplot(d, aes(end_temp, present_num)) +
    band(pres) +
    geom_jitter(aes(colour = lat), width = 0, height = 0.04, size = 1.8, alpha = 0.85) +
    scale_colour_lat(guide = "none") +
    scale_y_continuous(breaks = c(0, 0.5, 1), labels = c("None", "0.5", "Found")) +
    labs(x = "Air temperature at end of survey (°C)", y = "Anoles found?", title = "Presence")
  right <- ggplot(d, aes(end_temp, anoles)) +
    band(cnt) +
    geom_point(aes(colour = lat), size = 1.8, alpha = 0.85) +
    scale_colour_lat() +
    labs(x = "Air temperature at end of survey (°C)", y = "Anoles counted", title = "Counts")
  side_by_side(left, right)
}

# ---- Perch heights per site ------------------------------------------------------
fig_perch_sites <- function(anoles) {
  means <- anoles |>
    dplyr::group_by(site, lat) |>
    dplyr::summarise(
      n = dplyr::n(), mean = mean(height_cm),
      se = ifelse(n > 1, stats::sd(height_cm) / sqrt(n), NA_real_), .groups = "drop"
    )
  order <- means$site[order(means$lat)]
  set.seed(1)
  ggplot(anoles, aes(height_cm, factor(site, order))) +
    geom_jitter(aes(colour = lat), height = 0.18, width = 0, size = 0.9, alpha = 0.3) +
    geom_errorbar(data = means, aes(xmin = mean - 1.96 * se, xmax = mean + 1.96 * se, y = site),
                  width = 0, colour = slp[["night"]], linewidth = 0.7, inherit.aes = FALSE, na.rm = TRUE) +
    geom_point(data = means, aes(mean, site, fill = lat), shape = 21, size = 2.6,
               colour = slp[["night"]], inherit.aes = FALSE) +
    geom_text(data = means, aes(x = Inf, y = site, label = paste0("n = ", n)), hjust = 1.05,
              size = 2.4, colour = slp[["text_muted"]], family = plot_font, inherit.aes = FALSE) +
    scale_colour_lat(guide = "none") + scale_fill_lat(guide = "none") +
    labs(x = "Perch height (cm)", y = "Site (south to north)") +
    theme(panel.grid.major.y = element_blank())
}

# ---- Perch height vs latitude and night temperature, with model fits ----------
fig_perch_models <- function(anoles, models) {
  lat_grid <- tibble::tibble(lat = seq(min(anoles$lat), max(anoles$lat), length.out = 50)) |>
    dplyr::mutate(lat_c = lat - 32)
  d_t <- models$data_temp
  temp_grid <- tibble::tibble(end_temp = seq(min(d_t$end_temp), max(d_t$end_temp), length.out = 50)) |>
    dplyr::mutate(temp_c = end_temp - 20)
  line <- function(curve, x) list(
    geom_ribbon(data = curve, aes(.data[[x]], ymin = lo, ymax = hi), inherit.aes = FALSE,
                fill = slp[["bark"]], alpha = 0.15),
    geom_line(data = curve, aes(.data[[x]], fit), inherit.aes = FALSE, colour = slp[["bark"]], linewidth = 0.9)
  )
  set.seed(4)
  left <- ggplot(anoles, aes(lat, height_cm)) +
    geom_jitter(aes(colour = lat), width = 0.08, height = 0, size = 1, alpha = 0.45) +
    line(fitted_curve(models$lat_site, lat_grid), "lat") +
    scale_colour_lat(guide = "none") +
    scale_x_continuous(breaks = seq(26, 36, 2), labels = \(x) paste0(x, "°N")) +
    labs(x = "Site latitude", y = "Perch height (cm)", title = "Latitude")
  right <- ggplot(d_t, aes(end_temp, height_cm)) +
    geom_jitter(aes(colour = lat), width = 0.1, height = 0, size = 1, alpha = 0.45) +
    line(fitted_curve(models$temp_site, temp_grid), "end_temp") +
    scale_colour_lat() +
    labs(x = "Air temperature at end of survey (°C)", y = "Perch height (cm)", title = "Night temperature")
  side_by_side(left, right)
}
