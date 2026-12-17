## Step 1 · Read one site's survey spreadsheet ##
#
# Every site fills in the same Excel template (sleeping_lizard_survey_data.xlsx):
#
#   row 1   two banner cells: "SURVEY INFO ..." and "LIZARD INFO ..."
#   row 2   the 19 column names (DATE, START_TIME, ..., ENTERED_DATE)
#   row 3+  one row per lizard (or one row per survey night with no lizards)
#
# Why we read it this way:
# - col_types = "list" keeps every cell exactly as Excel stores it. If we let
#   R guess one type per column, a column whose first cell is text (the banner)
#   becomes text, and real Excel dates turn into serial numbers ("46307").
# - We look for the row whose first cell is "DATE" instead of assuming it is
#   row 2, so a sheet where someone inserted a row above still reads correctly.
# - We do not drop or change anything here. Every later step starts from
#   exactly what the sites typed, and `row` records the Excel row number so any
#   value can be traced back to its cell.

SURVEY_COLS <- c(
  "DATE", "START_TIME", "START_TEMP", "END_TIME", "END_TEMP",
  "PARTICIPANTS", "SURVEY_NOTES"
)
LIZARD_COLS <- c(
  "TIME", "SIGHTED_BY", "TYPE_PERCH", "HEIGHT_PERCH", "WIDTH_PERCH",
  "AIR_TEMP", "BODY_TEMP", "THERMAL_PHOTO", "LIZARDS_YN", "LIZARD_NOTES",
  "ENTERED_BY", "ENTERED_DATE"
)

read_survey_sheet <- function(path, site) {
  cells <- readxl::read_excel(
    path, sheet = 1, col_names = FALSE, col_types = "list",
    .name_repair = "minimal"
  )

  # find the header row
  first_col <- purrr::map_chr(cells[[1]], cell_to_text)
  header_row <- which(first_col == "DATE")[1]
  if (is.na(header_row)) stop(site, ": no header row starting with DATE")

  header <- purrr::map_chr(unlist(cells[header_row, ], recursive = FALSE), cell_to_text)
  missing_cols <- setdiff(c(SURVEY_COLS, LIZARD_COLS), header)
  if (length(missing_cols) > 0) {
    stop(site, ": missing columns ", paste(missing_cols, collapse = ", "))
  }

  body <- cells[-seq_len(header_row), seq_along(header)]
  names(body) <- header

  body |>
    dplyr::mutate(
      site = site,
      row = header_row + dplyr::row_number(), # Excel row number
      .before = 1
    ) |>
    dplyr::select(site, row, dplyr::all_of(c(SURVEY_COLS, LIZARD_COLS)))
}

# A list-column cell can be NULL, NA, a number, text or a date-time.
# Return it as one piece of text (or NA), trimming spaces.
cell_to_text <- function(x) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) return(NA_character_)
  if (inherits(x, "POSIXct")) return(format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
  out <- trimws(as.character(x))
  if (out == "") NA_character_ else out
}

# TRUE when a cell holds something (not empty, not only spaces)
is_filled <- function(col) !is.na(purrr::map_chr(col, cell_to_text))
