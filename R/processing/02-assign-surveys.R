## Step 2 · Drop empty and example rows, then link each lizard to its survey night ##
#
# The datasheet asks for the survey information (date, start/end time and
# temperature, participants) once per night, on the first row of that night.
# The rows below it describe the lizards found that night and leave the survey
# columns blank. To analyse each lizard we need to know which night it belongs
# to, so we copy ("carry down") the survey information onto the rows below.
#
# The rule (the same one used for the November update):
# - A row where ANY survey column is filled starts a new survey block. Its
#   survey values become the "current" survey.
# - A row where all survey columns are empty belongs to the current block and
#   takes the current survey's values.
# - A survey column that a row fills itself keeps its own value.
#
# Before that, two kinds of rows are removed:
# - fully empty rows (formatting left in the sheet), and
# - the worked example that ships with the template. It sits in row 3 of
#   every sheet, is dated 2025-09-25 (a year before the survey season) and is
#   not real data. We recognise it by that date only, so that no initials
#   appear in this code.
#
# Known limitation: GA-GSU typed several nights' lizards under a single survey
# row, so those lizards cannot be linked to the right night. They are flagged
# in step 6 and left out of the per-night analyses.

EXAMPLE_DATE <- "2025-09-25"

drop_empty_and_example_rows <- function(rows) {
  text <- dplyr::mutate(rows, dplyr::across(-c(site, row), \(col) purrr::map_chr(col, cell_to_text)))

  is_empty <- text |>
    dplyr::select(-c(site, row)) |>
    is.na() |>
    apply(1, all)

  is_example <- !is.na(text$DATE) & substr(text$DATE, 1, 10) == EXAMPLE_DATE

  rows[!is_empty & !is_example, ]
}

assign_surveys <- function(rows) {
  rows |>
    dplyr::group_by(site) |>
    dplyr::group_modify(\(site_rows, key) {
      starts_block <- site_rows |>
        dplyr::select(dplyr::all_of(SURVEY_COLS)) |>
        purrr::map(is_filled) |>
        purrr::reduce(`|`)
      # rows above the first survey row (rare) get their own block
      site_rows$survey_block <- cumsum(starts_block) + 1

      for (col in SURVEY_COLS) {
        # the value typed on the first row of each block
        block_value <- site_rows[[col]][match(site_rows$survey_block, site_rows$survey_block)]
        own_value_missing <- !is_filled(site_rows[[col]])
        site_rows[[col]][own_value_missing] <- block_value[own_value_missing]
      }
      site_rows
    }) |>
    dplyr::ungroup() |>
    dplyr::mutate(survey_block = paste0(site, "_", survey_block))
}
