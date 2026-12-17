## Copy the survey spreadsheets out of a Google Drive export ##
#
# The shared Drive folder (COLLABORATOR_PARENT) has one folder per site, with
# the survey spreadsheet, datasheet scans, logger files and photos. For the
# survey analyses we only need each site's sleeping_lizard_survey_data.xlsx.
#
# This script copies those files to
#   raw_data/<export-date>/surveys/<SITE>.xlsx
# and writes a small manifest (file size and md5 checksum), so we always know
# exactly which files a snapshot was built from. raw_data/ is gitignored: the
# spreadsheets contain volunteers' initials and never leave this computer.
#
# Usage (from the project root), after downloading and unzipping the export:
#   Rscript scripts/stage-drive-export.R <path/to/COLLABORATOR_PARENT> <YYYY-MM-DD>
# where the date is the day the export was downloaded.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2) stop("Usage: Rscript scripts/stage-drive-export.R <export-folder> <YYYY-MM-DD>")
export_dir <- args[1]
export_date <- as.Date(args[2])

# Folders in the Drive that are not survey sites
TEST_FOLDERS <- c("GA-GGC", "GA-GT")

sheets <- Sys.glob(file.path(export_dir, "*", "sleeping_lizard_survey_data.xlsx"))
sites <- basename(dirname(sheets))
keep <- !sites %in% TEST_FOLDERS
if (!any(keep)) stop("No survey spreadsheets found in ", export_dir)

out_dir <- file.path("raw_data", format(export_date), "surveys")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(sheets[keep], file.path(out_dir, paste0(sites[keep], ".xlsx")), overwrite = TRUE))

manifest <- data.frame(
  site = sites[keep],
  bytes = file.size(sheets[keep]),
  md5 = unname(tools::md5sum(sheets[keep]))
)
write.csv(manifest, file.path("raw_data", format(export_date), "manifest.csv"), row.names = FALSE)

# Sites registered in data/site_coords.csv but missing from the export (or new
# folders that are not registered yet) need attention before processing
registered <- read.csv("data/site_coords.csv")$site
message("Staged ", sum(keep), " survey sheets to ", out_dir)
if (length(setdiff(registered, sites))) message("Registered but missing from export: ", paste(setdiff(registered, sites), collapse = ", "))
if (length(setdiff(sites[keep], registered))) message("In export but not in data/site_coords.csv: ", paste(setdiff(sites[keep], registered), collapse = ", "))
