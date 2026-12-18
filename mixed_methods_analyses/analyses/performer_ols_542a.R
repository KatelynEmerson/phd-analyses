# 542a performer OLS (articulation and IOI).
#
# One ordinary regression per performer. Not a mixed model.
# Predictor z-scores are frozen on the piece sample. The outcome stays in
# musical units (gap percent of IOI; log note IOI). Run from the repo root:
#   Rscript analyses/performer_ols_542a.R
# All four pieces, including asynchrony: analyses/performer_ols.R

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

source("tools/pins.R")
source("tools/output_paths.R")
source("vendor/organ_score_expression/score_feature_v1_contract.R")
source("tools/playing_technique_colours.R")
source("../Speech_music/analyses/_performer_ols.R")

assert_pins()

run_performer_ols(
  pieces = "542a",
  family_names = c("articulation", "ioi")
)
