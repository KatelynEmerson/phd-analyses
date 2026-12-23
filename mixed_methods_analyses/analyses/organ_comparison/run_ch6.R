# Run every Chapter 6 script, in the order each one's outputs are needed.
# From the mixed_methods_analyses root:
#   Rscript analyses/organ_comparison/run_ch6.R
# Python scripts use CH6_PYTHON if set, otherwise python3.
# Stances, level against grammar, and awareness are in analyses/stances_paper/
# and are not part of this run.

args_cmd <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args_cmd, value = TRUE)
if (length(file_arg)) {
  root <- normalizePath(file.path(dirname(sub("^--file=", "", file_arg[1])), "..", ".."))
  setwd(root)
}
if (!file.exists("analyses/organ_comparison/step7e_helpers.R")) {
  stop("Run from the mixed_methods_analyses root (or via Rscript on this file).", call. = FALSE)
}

python <- Sys.getenv("CH6_PYTHON", unset = "python3")
Sys.setenv(TZ = "UTC", STEP7E_NO_MIN = "", STEP7E_NO_TIME_MIN = "")

r_scripts <- c(
  "step1_mean_tempo_by_organ.R",
  "step1b_median_tempo_by_organ.R",
  "step2_ibi_cv_by_organ.R",
  "step3_articulation_coverage.R",
  "step3_articulation_by_organ.R",
  "step3b_articulation_range.R",
  "step4_order_check.R",
  "step4b_changes_together.R",
  "step5_self_similarity.R",
  "step5b_asynchrony_self_similarity.R",
  "step5c_asynchrony_change_ms.R",
  "step5d_offset_chord_sets.R",
  "step5e_bars_35_44.R",
  "stepP_added_notes.R",
  "step6_listening_bars.R",
  "step6_listening_beats.R",
  "step6_12_tempo_maps.R",
  "step6_chapter_figures.R",
  "step8_self_similarity_figure.R",
  "step7e_fantasia_places.R",
  "step7e_fugue_places.R",
  "step7e_fugue_entries.R",
  "step7e_mi_places.R",
  "step7e_setM.R",
  "step7e_setM_own.R",
  "step7e_setN.R",
  "step7e_setN_all_pairs.R",
  "step7e_setO.R",
  "step7e_resolution_pairs.R",
  "step7e_phrase_transitions.R",
  "step7e_same_spot_contrasts.R",
  "step7e_vague_profiles.R",
  "step7e_setM_claims.R",
  "step7e_setN_claims.R",
  "step7e_setO_claims.R",
  "step7e_fantasia_claims.R",
  "step7e_fugue3942_claims.R",
  "step7e_fugue_entry_claims.R",
  "step7e_mi_claims.R",
  "step7e_located_places.R",
  "step7e_point_lists.R",
  "step7e_02_03_hold36.R",
  "step7e_06_08_lift121.R",
  "step7e_20_016_spread.R",
  "step7e_25_04_bass.R",
  "step7e_group_readings.R",
  "step7g_postplay_measures.R",
  "step7g_retests.R",
  "step7g_bar_split_ranks.R"
)
py_scripts <- c(
  "step7e_same_at_both_passages.py",
  "step8_same_at_both_consistency.py",
  "step8b_permutation_ps.py",
  "step7e_table64_counts.py"
)

run_one <- function(cmd) {
  message("\n--- ", cmd, " ---")
  status <- system(cmd)
  if (!identical(status, 0L)) stop("Stopped at: ", cmd, " (status ", status, ")", call. = FALSE)
}

for (script in r_scripts) {
  run_one(paste("Rscript", shQuote(file.path("analyses/organ_comparison", script))))
}
for (script in py_scripts) {
  run_one(paste(shQuote(python), shQuote(file.path("analyses/organ_comparison", script))))
}
message("\nChapter 6 run finished.")
