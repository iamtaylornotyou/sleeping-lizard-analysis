## Setup shared by every page ##
# Loads the packages and the project's own functions, and sets the plot theme.
# Each page runs this first (source("R/setup.R")), so all pages work the same.

suppressPackageStartupMessages({
  library(tidyverse)  # data handling (dplyr, tidyr, ...) and ggplot2
  library(kableExtra) # tables
})

source("R/plot-theme.R") # colours, fonts and theme_slp()
source("R/load-data.R")  # load_snapshot() and helpers
source("R/models.R")     # model fitting and tables
source("R/figures.R")    # one function per figure
set_plot_theme()

options(
  dplyr.summarise.inform = FALSE,
  knitr.table.html.attr = "quarto-disable-processing=true",
  knitr.kable.NA = ""
)
