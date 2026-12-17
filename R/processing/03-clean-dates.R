## Step 3 · Turn the DATE column into real dates, fixing known typos ##
#
# Most sites type the date into a date-formatted cell, so Excel stores a real
# date. A few dates were typed as text or contain a typo. We do NOT guess what
# a broken date should be. Each correction is written below, together with
# the site and the reason, so anyone can check it against the datasheet scan.
#
# If a new export contains a date that cannot be read, or one outside the
# survey season, processing stops and names the site and Excel row. The fix
# is then added to DATE_FIXES (after checking the scan), never patched silently.

DATE_FIXES <- tibble::tribble(
  ~site,       ~typed,        ~corrected,   ~reason,
  "GA-gordon", "2026-08-06",  "2026-10-06", "August is before the season started; the neighbouring rows are October",
  "GA-GSU",    "2026--11-04", "2026-11-04", "Doubled hyphen typed as text",
  "NC-queens", "2026-20-28",  "2026-10-28", "Month 20 does not exist; 10 (October) fits the survey sequence"
)

# The season window used to catch impossible dates (not to drop data)
SEASON_START <- as.Date("2026-09-01")

clean_dates <- function(rows, snapshot_date) {
  # real Excel dates -> "YYYY-MM-DD"; dates typed as text are kept exactly as typed
  typed <- purrr::map_chr(rows$DATE, \(x) {
    if (inherits(x, "POSIXct")) format(x, "%Y-%m-%d", tz = "UTC") else cell_to_text(x)
  })

  fixes <- dplyr::left_join(
    tibble::tibble(site = rows$site, typed = typed),
    DATE_FIXES,
    by = c("site", "typed")
  )
  fixed_text <- dplyr::coalesce(fixes$corrected, typed)
  date <- suppressWarnings(as.Date(fixed_text, format = "%Y-%m-%d"))

  bad <- is.na(date) | date < SEASON_START | date > as.Date(snapshot_date)
  if (any(bad)) {
    problems <- paste0("  ", rows$site[bad], " row ", rows$row[bad], ": '", typed[bad], "'")
    stop(
      "Dates that cannot be read or fall outside the season. Check the ",
      "datasheet scan and add a line to DATE_FIXES in R/processing/03-clean-dates.R:\n",
      paste(problems, collapse = "\n")
    )
  }

  rows |>
    dplyr::mutate(date = date, date_was_fixed = !is.na(fixes$corrected))
}
