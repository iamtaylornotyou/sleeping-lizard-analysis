## Step 4 · Turn measurements into numbers: temperatures, perch heights, times ##
#
# Temperatures (START_TEMP, END_TEMP, AIR_TEMP, BODY_TEMP) are in °C on the
# datasheet. Anything that is not a plain number (for example "~20" or "n/a")
# becomes NA and is counted in the processing log, so we see how much was lost.
#
# Perch height (HEIGHT_PERCH) should be in centimetres. Most sites type a
# plain number. Some type the unit too: "102cm" / "114 cm" (read as cm) or
# "2.7m" (metres, converted to cm by x 100). We convert ONLY these
# unambiguous patterns, record which unit was typed in `height_unit`, and any
# other text becomes NA and is counted in the log.
#
# Implausible heights: a value above MAX_HEIGHT_CM (10 m) is almost certainly
# a typo (e.g. "4540" for 454 or 45.4). We cannot know the intended value, so
# the height is set aside (NA), the lizard still counts as an anole, and the
# row is listed on the Data processing page so the site can check its datasheet.
#
# Times (START_TIME, END_TIME, TIME) are stored by Excel as a time of day on
# the dummy date 1899-12-31. We keep them as "HH:MM" text.

MAX_HEIGHT_CM <- 1000

parse_number <- function(col) {
  suppressWarnings(as.numeric(purrr::map_chr(col, cell_to_text)))
}

# The unit typed after the number: "cm", "m", or NA (plain number / unreadable)
height_unit <- function(col) {
  text <- tolower(purrr::map_chr(col, cell_to_text))
  dplyr::case_when(
    grepl("^[0-9.]+\\s*cm$", text) ~ "cm",
    grepl("^[0-9.]+\\s*m$", text) ~ "m",
    TRUE ~ NA_character_
  )
}

parse_height_cm <- function(col) {
  text <- tolower(purrr::map_chr(col, cell_to_text))
  unit <- height_unit(col)
  number <- suppressWarnings(as.numeric(sub("\\s*c?m$", "", text)))
  dplyr::case_when(
    unit == "m" ~ number * 100,
    unit == "cm" ~ number,
    TRUE ~ suppressWarnings(as.numeric(text))
  )
}

parse_time <- function(col) {
  purrr::map_chr(col, \(x) {
    if (inherits(x, "POSIXct")) return(format(x, "%H:%M", tz = "UTC"))
    if (is.numeric(x) && !is.na(x) && x < 1) { # a fraction of a day
      minutes <- round(x * 24 * 60)
      return(sprintf("%02d:%02d", minutes %/% 60, minutes %% 60))
    }
    cell_to_text(x)
  })
}

clean_values <- function(rows) {
  rows |>
    dplyr::mutate(
      start_time = parse_time(START_TIME),
      end_time = parse_time(END_TIME),
      time = parse_time(TIME),
      start_temp = parse_number(START_TEMP),
      end_temp = parse_number(END_TEMP),
      air_temp = parse_number(AIR_TEMP),
      body_temp = parse_number(BODY_TEMP),
      height_cm = parse_height_cm(HEIGHT_PERCH),
      height_unit = height_unit(HEIGHT_PERCH),
      height_set_aside = dplyr::if_else(!is.na(height_cm) & height_cm > MAX_HEIGHT_CM, height_cm, NA_real_),
      height_cm = dplyr::if_else(is.na(height_set_aside), height_cm, NA_real_),
      perch_type = tolower(purrr::map_chr(TYPE_PERCH, cell_to_text)),
      perch_width = purrr::map_chr(WIDTH_PERCH, cell_to_text)
    )
}
