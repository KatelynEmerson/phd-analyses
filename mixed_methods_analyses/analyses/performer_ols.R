# Performer OLS on 542a, 542b, MI, and MIV.
#
# Articulation, IOI, onset asynchrony, offset asynchrony. One ordinary
# regression per performer. Predictor z-scores are frozen on the piece sample.
# Asynchrony is chord grain, no spread cut. Run from the repo root:
#   Rscript analyses/performer_ols.R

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
  pieces = c("542a", "542b", "MI", "MIV"),
  family_names = names(performer_ols_families)
)
