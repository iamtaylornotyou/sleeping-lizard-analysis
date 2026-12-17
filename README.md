# Sleepy Lizard Project · Range-wide analysis

Analysis code and de-identified data for the range-wide surveys of the [Sleepy Lizard Project](https://iamtaylornotyou.github.io/Sleeping-Lizard-Project/), which asks when green anoles (*Anolis carolinensis*) stop sleeping exposed on vegetation as temperatures drop.

The documentation is a website that walks through every analysis and hosts the updates sent to collaborators. Start at the [**Start Here**](https://iamtaylornotyou.github.io/sleeping-lizard-analysis/) page. The [Data processing](https://iamtaylornotyou.github.io/sleeping-lizard-analysis/data-processing.html) page explains every step from the shared spreadsheets to the datasets.

The website is built with [Quarto](https://quarto.org) from the [paper_quarto_website_template](https://ggcostoya.github.io/paper_quarto_website_template/). All analyses and figures are in R.

**Contact:** sleepylizardproject@gmail.com

## Structure

```
_quarto.yml               site settings (navbar, theme, defaults)
theme.scss, styles.css    look of the site (palette of the project website)
index.qmd                 Start Here
data-processing.qmd       every processing step, with its code and log
survey-effort.qmd         where and when sites surveyed
seasonal-patterns.qmd     presence and counts through the season
temperature.qmd           night temperature vs presence and counts
perch-height.qmd          perch height vs latitude and temperature
updates.qmd               list of collaborator updates
updates/<date>.qmd        one page per update (reads its own snapshot)
updates/<date>/figures/   PDF figure pack of that update
updates/_template.qmd     template for the next update (not rendered)
R/processing/             the processing steps, one file per step
R/setup.R                 packages + project functions, sourced by every page
R/load-data.R             load a snapshot, analysis subsets, text helpers
R/models.R                statistical models
R/figures.R               one function per figure (pages and PDF packs)
R/plot-theme.R            colours, fonts, ggplot theme, save_figure()
scripts/                  stage an export, process it, build a figure pack
data/site_coords.csv      registered sites with approximate coordinates
data/snapshots/<date>/    de-identified processed data of each export
data/current/             copy of the latest snapshot (read by analysis pages)
_freeze/                  stored results of the code (lets CI publish without R)
raw_data/                 NOT in the repository: spreadsheets with personal data
```

## Privacy

The survey spreadsheets contain volunteers' names and initials. They stay in `raw_data/`, which is gitignored (as are all `.xlsx` files and `participants/` folders). Only the de-identified files written by `scripts/process-survey-data.R` (step 6 on the Data processing page) belong in the repository.

## Making a new update

1. **Download** the shared Drive folder (`COLLABORATOR_PARENT`) and unzip it.
2. **Stage** the survey sheets (copies each site's `sleeping_lizard_survey_data.xlsx` into `raw_data/<date>/surveys/` with a checksum manifest):
   `Rscript scripts/stage-drive-export.R <path/to/COLLABORATOR_PARENT> <download date YYYY-MM-DD>`
   New site folders must first be added to `data/site_coords.csv`.
3. **Process** (writes `data/snapshots/<date>/` and `data/current/`):
   `Rscript scripts/process-survey-data.R <download date>`
   If it stops on a date, check the datasheet scan and add the correction to `DATE_FIXES` in `R/processing/03-clean-dates.R`.
4. **Write the update**: copy `updates/_template.qmd` to `updates/<update date>.qmd`, set the date and `params`, and write the parts marked `EDIT`.
5. **Figure pack**: `Rscript scripts/make-update-pack.R <download date> <update date>`
6. **Render**. Analysis pages are frozen (`freeze: auto`) and do not notice new data, so re-render them explicitly, one file per `quarto render` call (given several files at once, Quarto 1.9 merges them into a single page):
   `for f in index.qmd data-processing.qmd survey-effort.qmd seasonal-patterns.qmd temperature.qmd perch-height.qmd updates/<update date>.qmd; do quarto render "$f"; done`
   then `quarto render` for the rest, and check with `quarto preview`.
7. **Publish**: commit everything, including `data/`, `updates/<update date>/figures/` and `_freeze/`, and push to `main`. The GitHub Action in `.github/workflows/publish.yml` republishes the site.

Older updates read their own snapshot, so they never change. Re-render one only if you change its text.

## Publishing for the first time

1. Render the whole site locally (`quarto render`) and commit everything, including `_freeze/`.
2. Push to `main`.
3. Run `quarto publish gh-pages` once, to create the `gh-pages` branch.
4. In the repository settings, set **Settings → Pages → Deploy from branch → `gh-pages`**. GitHub Pages on a free plan needs a public repository.

## Requirements

R ≥ 4.1 with `tidyverse`, `readxl`, `lme4`, `MASS`, `kableExtra`, `cowplot`, `sf`, `maps`, `ggrepel`, `showtext`; Quarto ≥ 1.5.
