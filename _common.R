# _common.R ----------------------------------------------------------------
# Sourced at the top of every chapter. It loads the project functions from
# R/ and attaches the packages used directly in chapter code. Results are
# read from the targets store with tar_read()/tar_load(); chapters never
# recompute expensive steps, so the report and the pipeline cannot disagree.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(targets)
})

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

ggplot2::theme_set(theme_bankx())
options(dplyr.summarise.inform = FALSE, pillar.sigfig = 4, digits = 4)
