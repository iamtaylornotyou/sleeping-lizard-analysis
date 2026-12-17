## Step 6 · Remove personal information and flag known data problems ##
#
# The repository and the website are public, so the processed data must not
# identify anyone. We remove:
#   PARTICIPANTS, SIGHTED_BY, ENTERED_BY     names / initials of volunteers
#   SURVEY_NOTES, LIZARD_NOTES               free text that can mention people
#   THERMAL_PHOTO, ENTERED_DATE              file names and bookkeeping
# From PARTICIPANTS we keep only the NUMBER of people on the survey (initials
# are separated by ".", ",", ";", "/" or spaces), a useful measure of effort.
#
# Site locations are approximate campus coordinates (data/site_coords.csv),
# not transect GPS points.
#
# Flag: GA-GSU typed several nights' lizards under one survey row (see step
# 2), so `night_linkable` is FALSE for that site. Its anoles count towards
# site totals and perch heights, but not towards per-night analyses.

UNLINKABLE_SITES <- c("GA-GSU")

count_participants <- function(col) {
  text <- purrr::map_chr(col, cell_to_text)
  n <- lengths(strsplit(text, "[.,;/[:space:]]+"))
  n[is.na(text)] <- NA_integer_
  as.integer(n)
}

deidentify <- function(rows) {
  rows |>
    dplyr::mutate(
      n_participants = count_participants(PARTICIPANTS),
      night_linkable = !site %in% UNLINKABLE_SITES
    ) |>
    dplyr::select(
      site, row, survey_block, date, date_was_fixed,
      start_time, end_time, start_temp, end_temp, n_participants,
      is_anole, anole_rule, time, perch_type, height_cm, height_unit, height_set_aside,
      perch_width, air_temp, body_temp, night_linkable
    )
}
