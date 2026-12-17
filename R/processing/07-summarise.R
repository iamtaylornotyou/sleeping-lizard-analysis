## Step 7 · Summarise: one row per survey night, one row per site ##
#
# survey nights (`survey_nights.rds`)
#   One row per site and date. `anoles` is the number of anole rows that
#   night, `present` is TRUE when at least one anole was found. Temperatures
#   and the number of participants are the first value recorded that night
#   (they are survey-level and identical on every row of a night).
#   A night with zero anoles is real data: it says that observers looked and
#   found none.
#
# sites (`site_summary.rds`)
#   One row for EVERY registered site in data/site_coords.csv, including sites
#   that have not entered data yet (0 nights), so maps and "still missing"
#   lists are complete.
#
# headline numbers (`stats.rds`)
#   The numbers quoted in the updates. Per-night percentages use linkable
#   nights only (GA-GSU excluded); totals of anoles and nights use all sites.

# first non-missing value; NA (of the right type) when all are missing
first_value <- function(x) x[!is.na(x)][1]

summarise_nights <- function(rows) {
  rows |>
    dplyr::group_by(site, date) |>
    dplyr::summarise(
      anoles = sum(is_anole),
      start_time = first_value(start_time),
      end_time = first_value(end_time),
      start_temp = first_value(start_temp),
      end_temp = first_value(end_temp),
      n_participants = first_value(n_participants),
      night_linkable = all(night_linkable),
      .groups = "drop"
    ) |>
    dplyr::mutate(present = anoles > 0, .after = anoles)
}

summarise_sites <- function(rows, nights, coords) {
  per_site <- nights |>
    dplyr::group_by(site) |>
    dplyr::summarise(
      nights = dplyr::n(),
      nights_with_anoles = sum(present),
      anoles = sum(anoles),
      first_night = min(date),
      last_night = max(date)
    )
  heights <- rows |>
    dplyr::filter(is_anole) |>
    dplyr::group_by(site) |>
    dplyr::summarise(
      n_height = sum(!is.na(height_cm)),
      mean_height_cm = mean(height_cm, na.rm = TRUE),
      sd_height_cm = stats::sd(height_cm, na.rm = TRUE)
    )

  coords |>
    dplyr::left_join(per_site, by = "site") |>
    dplyr::left_join(heights, by = "site") |>
    dplyr::mutate(
      dplyr::across(c(nights, nights_with_anoles, anoles, n_height), \(x) dplyr::coalesce(as.integer(x), 0L)),
      mean_height_cm = dplyr::if_else(n_height > 0, mean_height_cm, NA_real_),
      status = factor(
        dplyr::case_when(
          anoles > 0 ~ "Anoles found",
          nights > 0 ~ "Surveyed, no anoles yet",
          TRUE ~ "No data yet"
        ),
        levels = c("Anoles found", "Surveyed, no anoles yet", "No data yet")
      )
    )
}

compute_stats <- function(rows, nights, sites, snapshot_date) {
  linkable <- dplyr::filter(nights, night_linkable)
  list(
    snapshot_date = as.Date(snapshot_date),
    n_sites_registered = nrow(sites),
    n_sites_data = sum(sites$nights > 0),
    n_sites_anoles = sum(sites$anoles > 0),
    n_nights = nrow(nights),
    n_anoles = sum(nights$anoles),
    pct_nights_present = 100 * mean(linkable$present),
    first_night = min(nights$date),
    last_night = max(nights$date),
    mean_height_cm = mean(rows$height_cm[rows$is_anole], na.rm = TRUE),
    n_height = sum(!is.na(rows$height_cm[rows$is_anole]))
  )
}
