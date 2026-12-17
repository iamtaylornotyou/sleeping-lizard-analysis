## Process the staged survey spreadsheets into the de-identified datasets ##
#
# Input : raw_data/<export-date>/surveys/<SITE>.xlsx   (gitignored, private)
# Output: data/snapshots/<export-date>/
#           survey_rows.rds      one row per datasheet row, de-identified
#           survey_nights.rds    one row per site and survey night
#           site_summary.rds     one row per registered site
#           stats.rds            headline numbers
#           processing_log.rds   what every step did (shown on the website)
#         and the same files copied to data/current/ (read by the analysis pages)
#
# Each step is one function in R/processing/, explained step by step on the
# "Data processing" page of the website.
#
# Usage (from the project root):
#   Rscript scripts/process-survey-data.R <YYYY-MM-DD> [--no-current]
# --no-current builds the snapshot without replacing data/current/ (used to
# rebuild an older snapshot).

suppressPackageStartupMessages(library(dplyr))
for (f in sort(list.files("R/processing", full.names = TRUE))) source(f)

args <- commandArgs(trailingOnly = TRUE)
snapshot_date <- as.Date(args[1])
update_current <- !"--no-current" %in% args
raw_dir <- file.path("raw_data", format(snapshot_date), "surveys")
coords <- read.csv("data/site_coords.csv") |> as_tibble()

# The log: one line per step with rows in / rows out and what changed
log <- list()
log_step <- function(step, n_in, n_out, what) {
  log[[length(log) + 1]] <<- tibble(step = step, rows_in = n_in, rows_out = n_out, what = what)
}

# Step 1: read every sheet ---------------------------------------------------
files <- list.files(raw_dir, pattern = "\\.xlsx$", full.names = TRUE)
sites_in_export <- sub("\\.xlsx$", "", basename(files))
unregistered <- setdiff(sites_in_export, coords$site)
if (length(unregistered)) stop("Add these sites to data/site_coords.csv first: ", paste(unregistered, collapse = ", "))

raw <- purrr::map2(files, sites_in_export, read_survey_sheet) |> bind_rows()
log_step("1. Read sheets", NA, nrow(raw),
         sprintf("%d site spreadsheets read", length(files)))

# Step 2: drop empty / example rows, carry survey info down -----------------
rows <- drop_empty_and_example_rows(raw)
log_step("2a. Drop empty and template-example rows", nrow(raw), nrow(rows),
         sprintf("%d empty or example rows removed", nrow(raw) - nrow(rows)))

rows <- assign_surveys(rows)
log_step("2b. Link lizards to survey nights", nrow(rows), nrow(rows),
         sprintf("%d survey blocks found", n_distinct(rows$survey_block)))

# Step 3: dates ---------------------------------------------------------------
rows <- clean_dates(rows, snapshot_date)
log_step("3. Clean dates", nrow(rows), nrow(rows),
         sprintf("%d rows had a date corrected (%d typos in DATE_FIXES)",
                 sum(rows$date_was_fixed), nrow(DATE_FIXES)))

# Step 4: numbers -------------------------------------------------------------
before_height <- purrr::map_chr(rows$HEIGHT_PERCH, cell_to_text)
before_end_temp <- purrr::map_chr(rows$END_TEMP, cell_to_text)
rows <- clean_values(rows)
log_step("4. Clean measurements", nrow(rows), nrow(rows),
         sprintf("%d heights typed with \"cm\" and %d in metres (converted); %d heights above 10 m set aside; %d heights and %d end temperatures not readable as numbers (set to NA)",
                 sum(rows$height_unit %in% "cm"), sum(rows$height_unit %in% "m"),
                 sum(!is.na(rows$height_set_aside)),
                 sum(!is.na(before_height) & is.na(rows$height_cm) & is.na(rows$height_set_aside)),
                 sum(!is.na(before_end_temp) & is.na(rows$end_temp))))

# Step 5: anole or not --------------------------------------------------------
rows <- classify_rows(rows)
rule_counts <- count(rows, anole_rule)
log_step("5. Classify rows", nrow(rows), nrow(rows),
         paste(sprintf("%s: %d", rule_counts$anole_rule, rule_counts$n), collapse = "; "))

# Step 6: de-identify -------------------------------------------------------
rows <- deidentify(rows)
log_step("6. Remove personal information", nrow(rows), nrow(rows),
         sprintf("names, initials and free-text notes removed; %d columns kept", ncol(rows)))

# Step 7: summaries -----------------------------------------------------------
nights <- summarise_nights(rows)
sites <- summarise_sites(rows, nights, coords)
stats <- compute_stats(rows, nights, sites, snapshot_date)
log_step("7. Summarise", nrow(rows), nrow(nights),
         sprintf("%d survey nights at %d sites; %d anoles", nrow(nights), stats$n_sites_data, stats$n_anoles))

processing_log <- bind_rows(log)

# Save ------------------------------------------------------------------------
save_all <- function(dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(rows, file.path(dir, "survey_rows.rds"))
  saveRDS(nights, file.path(dir, "survey_nights.rds"))
  saveRDS(sites, file.path(dir, "site_summary.rds"))
  saveRDS(stats, file.path(dir, "stats.rds"))
  saveRDS(processing_log, file.path(dir, "processing_log.rds"))
}
save_all(file.path("data", "snapshots", format(snapshot_date)))
if (update_current) save_all(file.path("data", "current"))

print(processing_log, width = 200)
str(stats)
