# Whole-beat IBI helpers. Same construction as
# fugue_analyses/542b/IBI/_tempo_map_helpers.R (and rhythmic_accents).
# Do not copy notes.csv; callers read it from organ_score_expression.

filter_whole_beat_onsets <- function(df, bar_offset = NULL, tol = 1e-9) {
  if (is.null(bar_offset)) {
    if (!"bar_offset" %in% names(df)) {
      bar_offset <- 0
    } else {
      return(
        df %>%
          dplyr::filter(
            dplyr::near((.data$onset_beat + .data$bar_offset) %% 1, 0, tol = tol)
          )
      )
    }
  }
  df %>%
    dplyr::filter(
      dplyr::near((.data$onset_beat + bar_offset) %% 1, 0, tol = tol)
    )
}

tempo_map_bar_axis_breaks <- function(max_x) {
  max_x <- ceiling(max_x)
  if (max_x <= 1) {
    return(1)
  }
  c(1, seq(5, max_x, by = 5))
}
