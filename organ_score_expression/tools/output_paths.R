# Shared helpers for organising analysis outputs under output/<domain>/<area>/.
#
# In this repo the primary area is:
#   output/analyses/{figures,summaries,models,outliers,audit}/[<analysis>/]
#   output_fig("analyses", "name.png")
# Analyses nest by analysis topic from the filename (or topic = "...").
#   e.g. output/analyses/figures/check_model/
#
# Grouping-accent excerpt paths remain so iso-run *builders* can still source
# this file. Metrical-hierarchy paper areas are unused here.
#
# Categories:
#   figures/   - plots only
#   summaries/ - aggregated profiles and result tables
#   models/    - regression coefficients and model comparisons
#   outliers/  - outlier diagnostics and flagged rows
#   audit/     - event-level tables and filter logs
#
# For IBI, asynchrony, and rhythmic_grouping, files are nested further by
# analysis topic (question-based folders). Scripts keep calling
# output_fig(area, filename); topic routing is automatic from the filename.
# Pass topic = "..." to override.
#
# Combined and articulation nest by analysis family first:
#   output/metrical_hierarchy/combined/{general,raw,...}/{figures,summaries,...}/
#   output/metrical_hierarchy/articulation/{piece_overlap,fugue_subject,pca,metrical,
#                        note_regression,clustering,general}/{figures,summaries,...}/
#   (same families under output/metrical_hierarchy/articulation_average_onset/)
# Note-regression *figures* nest once more:
#   note_regression/figures/{Organs pooled,By organ}/

output_categories <- c(
  "figures",
  "summaries",
  "models",
  "outliers",
  "audit"
)

# Combined and articulation nest by family first, then by category.
combined_output_families <- c(
  "general",
  "raw",
  "within_beat_rhythm_controlled",
  "within_beat_profile_controlled"
)

metrical_hierarchy_output_areas <- c(
  "articulation",
  "articulation_average_onset",
  "IOI",
  "IBI",
  "articulation_timing",
  "articulation_timing_average_onset",
  "asynchrony",
  "combined"
)

# Analysis scripts live under metrical_hierarchy/<area>/,
# grouping_accents/, or rhythmic_grouping (inactive)/.
analysis_script_dir <- function(area) {
  if (identical(area, "rhythmic_grouping")) {
    return("rhythmic_grouping (inactive)")
  }
  if (identical(area, "grouping_accents")) {
    return("grouping_accents")
  }
  file.path("metrical_hierarchy", area)
}

grouping_accents_excerpt_dirs <- c(
  "542b/subjects",
  "542b/subjects/isochronous_runs",
  "542b/subjects/SENSITIVITY_pm4bar_local_tempo",
  "542b/voices",
  "542b/voices/isochronous_runs",
  "542b/voices/SENSITIVITY_pm4bar_local_tempo",
  "542a",
  "542a/isochronous_runs",
  "542a/SENSITIVITY_pm4bar_local_tempo",
  "MI",
  "MI/isochronous_runs",
  "MI/SENSITIVITY_pm4bar_local_tempo",
  "MIV",
  "MIV/isochronous_runs",
  "MIV/SENSITIVITY_pm4bar_local_tempo",
  "SENSITIVITY_pm4bar_local_tempo"
)

# Root of an area's outputs: output/metrical_hierarchy/IBI,
# output/grouping_accents, output/rhythmic_grouping (inactive), …
output_area_parts <- function(area) {
  if (identical(area, "analyses")) {
    return(c("output", "analyses"))
  }
  if (identical(area, "rhythmic_grouping")) {
    return(c("output", "rhythmic_grouping (inactive)"))
  }
  if (identical(area, "grouping_accents")) {
    return(c("output", "grouping_accents"))
  }
  if (identical(area, "midi_coverage")) {
    return(c("output", "midi_coverage"))
  }
  if (area %in% metrical_hierarchy_output_areas) {
    return(c("output", "metrical_hierarchy", area))
  }
  c("output", area)
}

output_area_root <- function(area) {
  do.call(file.path, as.list(output_area_parts(area)))
}

# Manuscript figure scripts live in figures/; generated files go here.
# grouping_accents → output/grouping_accents/paper/{figures,summaries,models}
# metrical_hierarchy → output/metrical_hierarchy/paper/{figures,summaries,models}
paper_output_root <- function(domain = c("grouping_accents", "metrical_hierarchy")) {
  domain <- match.arg(domain)
  if (identical(domain, "grouping_accents")) {
    file.path("output", "grouping_accents", "paper")
  } else {
    file.path("output", "metrical_hierarchy", "paper")
  }
}

paper_output <- function(domain, category, filename) {
  if (!category %in% output_categories) {
    stop("Unknown output category: ", category)
  }
  dest <- file.path(paper_output_root(domain), category)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  file.path(dest, filename)
}

paper_fig <- function(domain, filename) {
  paper_output(domain, "figures", filename)
}

paper_summary <- function(domain, filename) {
  paper_output(domain, "summaries", filename)
}

paper_model <- function(domain, filename) {
  paper_output(domain, "models", filename)
}

articulation_output_areas <- c("articulation", "articulation_average_onset")

articulation_output_families <- c(
  "piece_overlap",
  "fugue_subject",
  "pca",
  "metrical",
  "note_regression",
  "clustering",
  "general"
)

note_regression_figure_folders <- c("Organs pooled", "By organ")

is_articulation_output_area <- function(area) {
  identical(area, "articulation") || identical(area, "articulation_average_onset")
}

init_output_dirs <- function(area) {
  root <- output_area_root(area)
  families <- if (identical(area, "combined")) {
    combined_output_families
  } else if (is_articulation_output_area(area)) {
    articulation_output_families
  } else {
    NULL
  }
  if (!is.null(families)) {
    for (family in families) {
      for (category in output_categories) {
        dir.create(
          file.path(root, family, category),
          recursive = TRUE,
          showWarnings = FALSE
        )
      }
    }
    if (is_articulation_output_area(area)) {
      for (organ_folder in note_regression_figure_folders) {
        dir.create(
          file.path(root, "note_regression", "figures", organ_folder),
          recursive = TRUE,
          showWarnings = FALSE
        )
      }
    }
  } else if (identical(area, "rhythmic_grouping")) {
    for (category in output_categories) {
      dir.create(file.path(root, category), recursive = TRUE, showWarnings = FALSE)
      topics <- if (identical(category, "figures")) {
        rhythmic_grouping_figure_topics
      } else {
        rhythmic_grouping_table_topics
      }
      for (topic in topics) {
        dir.create(
          file.path(root, category, topic),
          recursive = TRUE,
          showWarnings = FALSE
        )
      }
    }
  } else if (identical(area, "grouping_accents")) {
    for (excerpt in c(grouping_accents_excerpt_dirs, "paper")) {
      for (category in output_categories) {
        dir.create(
          file.path(root, excerpt, category),
          recursive = TRUE,
          showWarnings = FALSE
        )
      }
    }
  } else {
    for (category in output_categories) {
      dir.create(file.path(root, category), recursive = TRUE, showWarnings = FALSE)
    }
  }
  invisible(root)
}

rhythmic_grouping_figure_topics <- c(
  "1. Stream views",
  "2. Boundary audit",
  "3. Coincidence with metre",
  "4. Normative profiles",
  "5. Model comparisons",
  "6. Performer variation",
  "7. Strategy features",
  "8. Sample checks",
  "9. Score events"
)

rhythmic_grouping_table_topics <- c(
  "score_events",
  "stream_views",
  "boundary_audit",
  "coincidence",
  "normative_profiles",
  "model_comparisons",
  "performer_variation",
  "strategy_features",
  "sample_checks"
)

# Map unnumbered (or already numbered) figure folder names to the numbered layout.
number_rhythmic_grouping_figure_topic <- function(topic) {
  if (is.null(topic) || length(topic) == 0 || is.na(topic) || !nzchar(topic)) {
    return(topic)
  }
  topic <- as.character(topic)
  numbered <- c(
    "Stream views" = "1. Stream views",
    "Boundary audit" = "2. Boundary audit",
    "Coincidence with metre" = "3. Coincidence with metre",
    "Normative profiles" = "4. Normative profiles",
    "Model comparisons" = "5. Model comparisons",
    "Performer variation" = "6. Performer variation",
    "Strategy features" = "7. Strategy features",
    "Sample checks" = "8. Sample checks",
    "Score events" = "9. Score events"
  )
  if (topic %in% numbered) {
    return(topic)
  }
  if (topic %in% names(numbered)) {
    return(unname(numbered[[topic]]))
  }
  stripped <- sub("^[0-9]+\\.\\s*", "", topic)
  if (stripped %in% names(numbered)) {
    return(unname(numbered[[stripped]]))
  }
  topic
}

classify_rhythmic_grouping_topic <- function(category, filename) {
  name <- tolower(basename(filename))
  is_fig <- identical(category, "figures")
  folder <- function(figure_name, table_name) {
    if (is_fig) {
      number_rhythmic_grouping_figure_topic(figure_name)
    } else {
      table_name
    }
  }

  if (grepl("sample_check", name)) {
    return(folder("Sample checks", "sample_checks"))
  }
  if (grepl("strategy", name)) {
    return(folder("Strategy features", "strategy_features"))
  }
  if (grepl("performer", name)) {
    return(folder("Performer variation", "performer_variation"))
  }
  if (grepl("model|anova|glance|coefficient", name)) {
    return(folder("Model comparisons", "model_comparisons"))
  }
  if (grepl("ibi_profile|outcome_profile|normative|articulation_gap|asynchrony_spread|log_relative_ioi_by_beat|ibi_by_completed", name)) {
    return(folder("Normative profiles", "normative_profiles"))
  }
  if (grepl("coincid|conflict|metre", name)) {
    return(folder("Coincidence with metre", "coincidence"))
  }
  if (grepl("boundary|group_end_vs_other", name)) {
    return(folder("Boundary audit", "boundary_audit"))
  }
  if (grepl("unison|texture|outer_voice|stream|by_view|score_event_count", name)) {
    return(folder("Stream views", "stream_views"))
  }
  folder("Score events", "score_events")
}

classify_grouping_accents_excerpt <- function(filename) {
  name <- tolower(basename(filename))
  if (grepl("542b.*subject|subject.*542b", name)) {
    return("542b/subjects")
  }
  if (grepl("542b.*voice|voice.*542b", name)) {
    return("542b/voices")
  }
  piece <- .piece_from_filename(name)
  if (!is.na(piece)) {
    return(piece)
  }
  NA_character_
}

# --- Topic classification (IBI / asynchrony / rhythmic grouping) -------------


.piece_from_filename <- function(name) {
  if (grepl("(^|[^a-z0-9])542a([^a-z0-9]|$)", name, ignore.case = TRUE)) {
    return("542a")
  }
  if (grepl("(^|[^a-z0-9])542b([^a-z0-9]|$)", name, ignore.case = TRUE)) {
    return("542b")
  }
  if (grepl("(^|[^a-z0-9])miv([^a-z0-9]|$)|mendelssohniv|mendelssohn_iv", name, ignore.case = TRUE)) {
    return("MIV")
  }
  if (grepl("(^|[^a-z0-9])mi([^a-z0-9]|$)|mendelssohni([^a-z0-9iv]|$)", name, ignore.case = TRUE)) {
    return("MI")
  }
  NA_character_
}

classify_ibi_topic <- function(category, filename) {
  name <- tolower(basename(filename))

  if (identical(category, "figures")) {
    if (grepl("tempo_effects", name)) {
      return("Tempo effects")
    }
    if (grepl("shape_template", name)) {
      piece <- .piece_from_filename(name)
      if (!is.na(piece)) {
        return(file.path("Shape templates", piece))
      }
      return("Shape templates")
    }
    if (grepl("hdbscan", name)) {
      piece <- .piece_from_filename(name)
      if (!is.na(piece)) {
        return(file.path("HDBSCAN", piece))
      }
      return("HDBSCAN")
    }
    if (grepl("kmeans|k-means|_scree_organ|tempo_plot_.*kmeans|tempo_plot_.*_all_takes|tempo_plot_mendelssohn", name)) {
      piece <- .piece_from_filename(name)
      if (is.na(piece) && grepl("mendelssohniv|mendelssohn_iv", name)) piece <- "MIV"
      if (is.na(piece) && grepl("mendelssohni", name)) piece <- "MI"
      if (!is.na(piece)) {
        return(file.path("K-means", piece))
      }
      return("K-means")
    }
    if (grepl("^pca_|pca_fugue", name)) {
      return("PCA")
    }
    if (grepl("random_slope", name)) {
      return("Random slopes")
    }
    if (grepl("subject_combined|subject_first|subject_last|subject_start|subject_end", name)) {
      return("Fugue subject statements")
    }
    if (grepl("two_bar_b13", name)) {
      return("Two-bar hierarchy")
    }
    if (grepl("hierarchy_by_pulse|ibi_pulse_shape", name)) {
      return("Hierarchy by pulse")
    }
    if (grepl(
      "progression|factor_regression|demographics_ibi|ibi_hierarchy_(trajectory|early|slope|by_piece)|performer_hierarchy_ranking|performer_demographics_ibi",
      name
    )) {
      return("Progression & demographics")
    }
    if (grepl("joint_timing|texture_controlled|leave_one_bar|beat1_beat4|outlier_bar_sensitivity", name)) {
      return("Joint timing diagnostics")
    }
    if (grepl("ibi_beat_nested|nested_regression", name)) {
      return("Nested regression")
    }
    if (grepl(
      "tempo_|p_mean_sd|p_.*_organ_direction|p_scatter_.*organ|df_beat_onsets",
      name
    )) {
      return("Tempo maps")
    }
    return(NA_character_)
  }

  # summaries / models (snake_case topics); outliers stay flat unless nested later
  if (grepl("tempo_effects", name)) {
    return("tempo_effects")
  }
  if (grepl("shape_template", name)) {
    return("shape_templates")
  }
  if (grepl("hdbscan", name)) {
    return("hdbscan")
  }
  if (grepl("kmeans", name)) {
    return("kmeans")
  }
  if (grepl("^pca_|pca_fugue", name)) {
    return("pca")
  }
  if (grepl("542b_subject_random_slope|subject_combined|subject_first|subject_last", name)) {
    return("subject_statements")
  }
  if (grepl("random_slope", name)) {
    return("random_slopes")
  }
  if (grepl("two_bar_b13", name)) {
    return("two_bar_b13")
  }
  if (grepl("hierarchy_by_pulse|ibi_pulse_shape|pulse_region_ibi", name)) {
    return("hierarchy_by_pulse")
  }
  if (grepl(
    "progression|factor_regression|demographics_ibi|ibi_hierarchy_|performer_hierarchy|performer_piece_organ_scores|performer_scores_by_piece|regular_organs_ibi",
    name
  ) && !grepl("hierarchy_by_pulse|ibi_pulse_shape|pulse_region_ibi", name)) {
    return("progression_demographics")
  }
  if (grepl("joint_timing|leave_one_bar|bars_longest|bars_shortest|texture_controlled", name)) {
    return("joint_timing")
  }
  if (grepl("ibi_beat_nested|nested_regression", name)) {
    return("nested_regression")
  }
  if (grepl("tempo_|tempo_mean|df_beat_onsets", name) || identical(name, "tempo_mean_sd.csv")) {
    return("tempo")
  }

  NA_character_
}

classify_asynchrony_topic <- function(category, filename) {
  name <- tolower(basename(filename))

  if (identical(category, "figures")) {
    if (grepl("tempo_effects", name)) {
      return("Tempo effects")
    }
    if (grepl("offset_kmeans|offset_asynchrony_kmeans|offset_scree", name)) {
      piece <- .piece_from_filename(name)
      if (!is.na(piece)) {
        return(file.path("Offset k-means", piece))
      }
      return("Offset k-means")
    }
    if (grepl("outlier|final_bars", name)) {
      return("Outliers & final bars")
    }
    if (grepl("empty_asynchrony_bars|empty_metrical", name)) {
      return("Coverage diagnostics")
    }
    if (grepl("normality", name)) {
      # Kept with chord-texture regression figures (existing layout).
      return("Chord-texture regression")
    }
    if (grepl("feature_|texture", name)) {
      return("Chord-texture regression")
    }
    if (grepl(
      "demographics|geo_exposure|hierarchy_by_pulse|pulse_region|regular_organs_asynchrony|teachers_",
      name
    )) {
      return("Demographics & pulse")
    }
    if (grepl(
      "factor_significance|hierarchy_scatter|strong_weak|piece_corpus|regression_slopes|performer_slopes",
      name
    )) {
      return("Hierarchy & organ-piece")
    }
    if (grepl(
      "direction|downward_release|strike_order|registral_lead|signed_direction",
      name
    )) {
      return("Registral direction")
    }
    if (grepl(
      "performer_heatmap|performer_profile|performer_ranking|performer_overall",
      name
    )) {
      return("Performer profiles")
    }
    if (grepl("amount", name)) {
      return("Metrical amount")
    }
    return(NA_character_)
  }

  if (grepl("tempo_effects", name)) {
    return("tempo_effects")
  }
  if (grepl("offset_kmeans", name)) {
    return("offset_kmeans")
  }
  if (grepl("final_bar", name) || (grepl("outlier", name) && !grepl("removed_events", name))) {
    # summaries/outliers_final_bars holds final-bar score tables;
    # bar outlier CSVs stay under outliers/ (flat) via output_outlier().
    if (identical(category, "summaries") && grepl("final_bar", name)) {
      return("outliers_final_bars")
    }
  }
  if (grepl("empty_metrical|normality|param_vs_bootstrap|bootstrap", name)) {
    return("coverage_diagnostics")
  }
  if (grepl("feature_|event_texture|texture_regression", name)) {
    return("chord_texture")
  }
  if (grepl(
    "demographics|geo_exposure|hierarchy_by_pulse|pulse_region|teachers_|english_accent|categorical_sparsity",
    name
  )) {
    return("demographics_pulse")
  }
  # Piece-level registral models/tables (not cross-piece organ/hierarchy models).
  if (
    grepl(
      "asynchrony_piece_direction|direction_counts|direction_tests|registral_lead|signed_direction",
      name
    ) ||
      (
        grepl("direction_model|offset_asynchrony_direction", name) &&
          !grepl("organ_|hierarchy_alignment|by_piece_direction", name)
      )
  ) {
    return("registral_direction")
  }
  if (grepl(
    "factor_significance|hierarchy_|organ_|piece_contrast|tempo_regression|performer_slopes|piece_corpus|strong_weak|direction_by_organ|organ_paired|organ_amount|organ_direction|piece_amount|regression_display|regression_slopes|by_piece_direction",
    name
  ) && !grepl("hierarchy_by_pulse", name)) {
    return("hierarchy_organ_piece")
  }
  if (grepl(
    "performer_heatmap|performer_profile|performer_ranking|performer_overall|performer_beat_interaction",
    name
  )) {
    return("performer_profiles")
  }
  if (grepl(
    "amount|metrical_asynchrony_profile|bar_metrics|piece_bar_profile|piece_profile_summary",
    name
  )) {
    return("metrical_amount")
  }

  NA_character_
}

normalize_combined_family <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
    return(NA_character_)
  }
  key <- as.character(x[[1]])
  if (identical(key, "Within-beat profile controlled")) {
    return("within_beat_profile_controlled")
  }
  key
}

classify_combined_family <- function(filename) {
  name <- tolower(basename(filename))
  if (grepl(
    paste0(
      "within_beat_rhythm_controlled|rhythm_controlled|",
      "within_beat_rhythm_texture|note_count"
    ),
    name
  )) {
    return("within_beat_rhythm_controlled")
  }
  if (grepl(
    "within_beat_profile|within_beat_articulation|within_beat_asynchrony",
    name
  )) {
    return("within_beat_profile_controlled")
  }
  if (grepl("metrical", name)) {
    return("raw")
  }
  "general"
}

# Combined topic is family[/timing][/<scope>][/<technique>].
classify_combined_topic <- function(category, filename) {
  classify_combined_family(filename)
}

classify_articulation_family <- function(filename) {
  name <- tolower(basename(filename))

  if (grepl("note_articulation_regression|note_regression", name)) {
    return("note_regression")
  }
  if (grepl("clustering", name)) {
    return("clustering")
  }
  if (grepl("^pca_|pca_fugue|pca_mi_|pca_miv", name)) {
    return("pca")
  }
  if (grepl("subject_|fugue_subject|pedal_end", name)) {
    return("fugue_subject")
  }
  if (grepl(
    paste0(
      "all_metrical_articulation|random_slope|",
      "demographics_articulation|articulation_tempo"
    ),
    name
  )) {
    return("metrical")
  }
  if (grepl(
    paste0(
      "space_before_beat|metrical_after_previous|",
      "metrical_residual|articulation_before_beat"
    ),
    name
  )) {
    return("metrical")
  }
  if (grepl(
    paste0(
      "tempo_plot_|overlap_seconds|overlap_pct|",
      "articulation_by_birth|articulation_by_performer"
    ),
    name
  )) {
    return("piece_overlap")
  }

  "general"
}

# Note-regression PNGs: pooled vs E/Q-stratified (filename suffix `_by_organ`).
classify_note_regression_figure_folder <- function(filename) {
  name <- tolower(basename(filename))
  if (!grepl("note_articulation_regression", name)) {
    return(NA_character_)
  }
  if (grepl("_by_organ(\\.[^.]+)?$", name) || grepl("_by_organ_", name)) {
    return("By organ")
  }
  "Organs pooled"
}

parse_articulation_family <- function(topic_dir, filename) {
  family_from_file <- classify_articulation_family(filename)
  if (is.null(topic_dir) || length(topic_dir) == 0 ||
        is.na(topic_dir[[1]]) || !nzchar(topic_dir[[1]])) {
    return(family_from_file)
  }
  parts <- strsplit(as.character(topic_dir[[1]]), "/", fixed = TRUE)[[1]]
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0) {
    return(family_from_file)
  }
  if (parts[[1]] %in% articulation_output_families) {
    return(parts[[1]])
  }
  family_from_file
}

parse_combined_topic <- function(topic_dir, filename) {
  family_from_file <- classify_combined_family(filename)
  if (is.null(topic_dir) || length(topic_dir) == 0 ||
        is.na(topic_dir[[1]]) || !nzchar(topic_dir[[1]])) {
    return(list(family = family_from_file, rest = NA_character_))
  }
  parts <- strsplit(as.character(topic_dir[[1]]), "/", fixed = TRUE)[[1]]
  parts <- parts[nzchar(parts)]
  if (length(parts) && identical(parts[[1]], "baseline")) {
    parts <- parts[-1]
  }
  if (length(parts) == 0) {
    return(list(family = family_from_file, rest = NA_character_))
  }
  first <- normalize_combined_family(parts[[1]])
  if (first %in% combined_output_families) {
    rest <- if (length(parts) > 1L) {
      paste(parts[-1], collapse = "/")
    } else {
      NA_character_
    }
    return(list(family = first, rest = rest))
  }
  list(family = family_from_file, rest = paste(parts, collapse = "/"))
}

classify_analyses_topic <- function(filename) {
  name <- tolower(basename(filename))
  if (grepl("schematic|performance_accents", name)) {
    return("schematics")
  }
  if (grepl("check_model|ols_vs_lmer|_lmer_|ols_wp", name)) {
    return("check_model")
  }
  if (grepl("v1_vif|(^|_)vif([._]|$)", name)) {
    return("vif")
  }
  if (grepl("phrase_vs_bisesi", name)) {
    return("phrase_vs_bisesi")
  }
  if (grepl("collinearity", name)) {
    return("collinearity")
  }
  if (grepl("canonic_mean_beta", name)) {
    return("canonic")
  }
  if (grepl("jones_mean_profile|mean_profile_svr", name)) {
    return("jones_svr")
  }
  if (grepl("performer_agreement", name)) {
    return("performer_agreement")
  }
  if (grepl("pedal_manual_asynchrony", name)) {
    return("pedal_manual_asynchrony")
  }
  if (grepl("onset_offset_asynchrony", name)) {
    return("onset_offset_asynchrony")
  }
  if (grepl("ioi_articulation", name)) {
    return("ioi_articulation")
  }
  if (grepl("gap80_spotcheck|gap100", name)) {
    return("articulation_outliers")
  }
  if (grepl("signed_interval", name)) {
    return("signed_interval")
  }
  if (grepl(
    "articulation_v1|ioi_v1|onset_asynchrony_v1|offset_asynchrony_v1",
    name
  )) {
    return("score_feature")
  }
  NA_character_
}

#' Return topic subfolder for area/category/filename, or NA if none / flat.
classify_output_topic <- function(area, category, filename, topic = NULL) {
  result <- if (!is.null(topic) && !is.na(topic) && nzchar(topic)) {
    as.character(topic)
  } else if (identical(area, "analyses")) {
    classify_analyses_topic(filename)
  } else if (identical(area, "IBI")) {
    classify_ibi_topic(category, filename)
  } else if (identical(area, "asynchrony")) {
    classify_asynchrony_topic(category, filename)
  } else if (identical(area, "combined")) {
    classify_combined_topic(category, filename)
  } else if (is_articulation_output_area(area)) {
    classify_articulation_family(filename)
  } else if (identical(area, "rhythmic_grouping")) {
    classify_rhythmic_grouping_topic(category, filename)
  } else if (identical(area, "grouping_accents")) {
    classify_grouping_accents_excerpt(filename)
  } else {
    NA_character_
  }
  if (identical(area, "rhythmic_grouping") && identical(category, "figures")) {
    result <- number_rhythmic_grouping_figure_topic(result)
  }
  result
}

# --- Path builders -----------------------------------------------------------

output_path <- function(area, category, filename, topic = NULL, create = TRUE) {
  topic_dir <- classify_output_topic(area, category, filename, topic = topic)
  area_parts <- output_area_parts(area)
  if (identical(area, "combined")) {
    parsed <- parse_combined_topic(topic_dir, filename)
    parts <- c(area_parts, parsed$family, category)
    if (!is.na(parsed$rest) && nzchar(parsed$rest)) {
      parts <- c(parts, parsed$rest)
    }
  } else if (is_articulation_output_area(area)) {
    family <- parse_articulation_family(topic_dir, filename)
    parts <- c(area_parts, family, category)
    if (identical(family, "note_regression") && identical(category, "figures")) {
      organ_folder <- classify_note_regression_figure_folder(filename)
      if (!is.na(organ_folder) && nzchar(organ_folder)) {
        parts <- c(parts, organ_folder)
      }
    }
  } else if (identical(area, "grouping_accents")) {
    # Nest piece/excerpt first, then category:
    # output/grouping_accents/542b/subjects/{figures,summaries,...}/
    parts <- area_parts
    if (!is.na(topic_dir) && nzchar(topic_dir)) {
      parts <- c(parts, topic_dir)
    }
    parts <- c(parts, category)
  } else {
    parts <- c(area_parts, category)
    if (!is.na(topic_dir) && nzchar(topic_dir)) {
      parts <- c(parts, topic_dir)
    }
  }
  dir_path <- do.call(file.path, as.list(parts))
  if (isTRUE(create)) {
    dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
  }
  file.path(dir_path, basename(filename))
}

output_fig <- function(area, filename, topic = NULL) {
  output_path(area, "figures", filename, topic = topic)
}

output_summary <- function(area, filename, topic = NULL) {
  output_path(area, "summaries", filename, topic = topic)
}

output_model <- function(area, filename, topic = NULL) {
  output_path(area, "models", filename, topic = topic)
}

output_outlier <- function(area, filename, topic = NULL) {
  output_path(area, "outliers", filename, topic = topic)
}

output_audit <- function(area, filename, topic = NULL) {
  output_path(area, "audit", filename, topic = topic)
}

classify_output_csv <- function(filename) {
  name <- tolower(basename(filename))

  if (grepl("outlier|removed_events", name)) {
    return("outliers")
  }
  if (grepl(
    "events|filter_summary|before_.*filter|_raw_|audit",
    name
  )) {
    return("audit")
  }
  if (grepl("model_coefficient|model_comparison", name)) {
    return("models")
  }

  "summaries"
}

output_table <- function(area, filename, topic = NULL) {
  output_path(area, classify_output_csv(filename), filename, topic = topic)
}

#' Resolve an existing output path, preferring the topic-classified location
#' but falling back to a flat category path for older files.
resolve_output_path <- function(area, category, filename, topic = NULL) {
  preferred <- output_path(area, category, filename, topic = topic, create = FALSE)
  if (file.exists(preferred)) {
    return(preferred)
  }

  area_roots <- unique(c(
    output_area_root(area),
    file.path("output", area)
  ))

  candidates <- character()
  if (identical(area, "combined")) {
    topic_dir <- classify_output_topic(area, category, filename, topic = topic)
    parsed <- parse_combined_topic(topic_dir, filename)
    old_labels <- parsed$family
    if (identical(parsed$family, "within_beat_profile_controlled")) {
      old_labels <- c(old_labels, "Within-beat profile controlled")
    }
    rest <- parsed$rest
    for (root in area_roots) {
      for (fam_label in unique(old_labels)) {
        parts <- c(root, category, "baseline", fam_label)
        if (!is.na(rest) && nzchar(rest)) {
          parts <- c(parts, rest)
        }
        candidates <- c(
          candidates,
          file.path(do.call(file.path, as.list(parts)), basename(filename))
        )
      }
      candidates <- c(
        candidates,
        file.path(root, category, "baseline", basename(filename))
      )
    }
  }

  if (is_articulation_output_area(area)) {
    family <- classify_articulation_family(filename)
    for (root in area_roots) {
      candidates <- c(
        candidates,
        file.path(root, family, category, basename(filename))
      )
      if (identical(family, "note_regression") && identical(category, "figures")) {
        candidates <- c(
          candidates,
          file.path(root, family, category, "By organ", basename(filename)),
          file.path(root, family, category, "Organs pooled", basename(filename))
        )
      }
    }
  }

  for (root in area_roots) {
    candidates <- c(
      candidates,
      file.path(root, category, basename(filename))
    )
  }
  for (path in unique(candidates)) {
    if (file.exists(path)) {
      return(path)
    }
  }
  preferred
}

# Fallback glyph rate if grid measurement is unavailable. Caption (~9pt) is
# ~15 glyphs/in; the old 10 glyphs/in rate was sized for titles and left
# footers much narrower than the panels.
ggsave_wrap_chars_per_inch <- 15L

ggsave_count_lines <- function(text) {
  if (is.null(text) || length(text) != 1L || is.na(text) || !nzchar(text)) {
    return(0L)
  }
  length(strsplit(as.character(text), "\n", fixed = TRUE)[[1]])
}

ggsave_theme_size_pt <- function(plot, element_name, default) {
  el <- plot$theme[[element_name]]
  if (inherits(el, "element_text") && !is.null(el$size) && is.numeric(el$size[[1]]) &&
      is.finite(el$size[[1]])) {
    return(as.numeric(el$size[[1]]))
  }
  default
}

ggsave_usable_label_width_in <- function(width_in) {
  # plot.caption.position = "plot" spans the device; leave the 8pt L/R margins
  # applied below plus a small gutter so the last glyph is not clipped.
  max(0.75, width_in - (16 / 72) - 0.08)
}

ggsave_wrap_label <- function(text, width_in, size_pt = 9, face = "plain") {
  if (is.null(text) || length(text) != 1L || is.na(text) || !nzchar(text)) {
    return(text)
  }
  usable_in <- ggsave_usable_label_width_in(width_in)
  words <- unlist(
    strsplit(gsub("[[:space:]]+", " ", as.character(text)), " ", fixed = TRUE),
    use.names = FALSE
  )
  words <- words[nzchar(words)]
  if (length(words) == 0L) {
    return(text)
  }

  wrap_with_grid <- function() {
    gp <- grid::gpar(fontsize = size_pt, fontface = face)
    lines <- character()
    current <- words[[1]]
    for (w in words[-1]) {
      trial <- paste(current, w)
      tw <- as.numeric(grid::convertWidth(
        grid::grobWidth(grid::textGrob(trial, gp = gp)),
        "inches"
      ))
      # pdf(NULL) uses a condensed face vs ggplot's device sans; pad so
      # wrapped lines are not clipped on the right.
      if (is.finite(tw) && (tw * 1.18) <= usable_in) {
        current <- trial
      } else {
        lines <- c(lines, current)
        current <- w
      }
    }
    paste(c(lines, current), collapse = "\n")
  }

  measured <- tryCatch(
    {
      grDevices::pdf(NULL)
      on.exit(grDevices::dev.off(), add = TRUE)
      wrap_with_grid()
    },
    error = function(e) NULL
  )
  if (!is.null(measured) && nzchar(measured)) {
    return(measured)
  }

  em_in <- (size_pt / 72) * if (identical(face, "bold")) 0.58 else 0.52
  wrap_n <- max(20L, floor(usable_in / em_in))
  paste(strwrap(paste(words, collapse = " "), width = wrap_n), collapse = "\n")
}

prepare_plot_for_ggsave <- function(plot, width_in, height_in) {
  if (!inherits(plot, "ggplot")) {
    return(list(plot = plot, height = height_in))
  }

  title_pt <- ggsave_theme_size_pt(plot, "plot.title", 13)
  subtitle_pt <- ggsave_theme_size_pt(plot, "plot.subtitle", 9)
  caption_pt <- ggsave_theme_size_pt(plot, "plot.caption", 9)

  # Title/subtitle sit over the panel, not over left strips or y-axis titles.
  # Captions use plot.caption.position = "plot" and span the full device.
  panel_width_in <- max(3, width_in - 1.7)
  title <- ggsave_wrap_label(plot$labels$title, panel_width_in, size_pt = title_pt, face = "bold")
  subtitle <- ggsave_wrap_label(plot$labels$subtitle, panel_width_in, size_pt = subtitle_pt)
  caption <- ggsave_wrap_label(plot$labels$caption, width_in, size_pt = caption_pt)

  n_title <- ggsave_count_lines(title)
  n_subtitle <- ggsave_count_lines(subtitle)
  n_caption <- ggsave_count_lines(caption)

  extra_top_pt <- max(0L, (n_title - 1L) * 14L + (n_subtitle - 1L) * 11L)
  extra_bottom_pt <- max(0L, (n_caption - 1L) * 6L)
  extra_height <- (n_title - 1L) * 0.12 + (n_subtitle - 1L) * 0.12 + (n_caption - 1L) * 0.1

  plot <- plot +
    ggplot2::labs(title = title, subtitle = subtitle, caption = caption) +
    ggplot2::theme(
      # Opaque white canvas: ggplot2 ggsave defaults to transparent when
      # plot.background fill is unset (theme_minimal), which reads as black
      # in dark-mode image viewers.
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.key = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(
        t = 8 + extra_top_pt,
        r = 8,
        b = 8 + extra_bottom_pt,
        l = 8,
        unit = "pt"
      )
    )

  list(plot = plot, height = height_in + extra_height)
}

#' Save a ggplot (or cowplot grob) with subtitle-safe margins for narrow widths.
#'
#' Wraps title/subtitle/caption to the saved figure width (measured 9pt/title
#' glyphs, not a fixed 10 characters/inch), expands top/bottom margins for
#' multi-line labels, and adds height when extra lines are needed.
#' Device background is white unless `bg` is passed explicitly in `...`.
ggsave_fig <- function(filename, plot = ggplot2::last_plot(), width, height, dpi = 300, ...) {
  prepared <- prepare_plot_for_ggsave(plot, width, height)
  dots <- list(...)
  if (is.null(dots$bg)) {
    dots$bg <- "white"
  }
  args <- c(
    list(
      filename = filename,
      plot = prepared$plot,
      width = width,
      height = prepared$height,
      dpi = dpi
    ),
    dots
  )
  do.call(ggplot2::ggsave, args)
  invisible(filename)
}
