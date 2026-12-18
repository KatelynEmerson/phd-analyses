# Magnitude split + cosine template assignment for Beat 1–4 relative-tempo
# profiles. Not run directly; sourced by IBI/shape_templates_*.R.
#
# Relative tempo is BPM − bar mean: positive = faster (shorter IBI),
# negative = slower (lengthened beat / agogic accent).

ibi_shape_template_catalogue <- function() {
  raw <- rbind(
    lengthen_beat1 = c(-3, 1, 1, 1),
    lengthen_1_3 = c(-1, 1, -1, 1),
    lengthen_beat2 = c(1, -3, 1, 1),
    lengthen_beat3 = c(1, 1, -3, 1),
    lengthen_beat4 = c(1, 1, 1, -3),
    hurry_beat1 = c(3, -1, -1, -1),
    hurry_1_3 = c(1, -1, 1, -1),
    hurry_beat4 = c(-1, -1, -1, 3),
    rit_through_bar = c(3, 1, -1, -3),
    accel_through_bar = c(-3, -1, 1, 3)
  )
  colnames(raw) <- paste0("beat_", 1:4)
  labels <- c(
    lengthen_beat1 = "Lengthen beat 1 (S-w-w-w)",
    lengthen_1_3 = "Lengthen 1+3 (S-w-S-w)",
    lengthen_beat2 = "Lengthen beat 2",
    lengthen_beat3 = "Lengthen beat 3",
    lengthen_beat4 = "Lengthen beat 4",
    hurry_beat1 = "Hurry beat 1",
    hurry_1_3 = "Hurry 1+3",
    hurry_beat4 = "Hurry beat 4",
    rit_through_bar = "Rit. through bar",
    accel_through_bar = "Accel. through bar"
  )
  list(matrix = raw, labels = labels[rownames(raw)])
}

ibi_shape_label_levels <- function() {
  cat <- ibi_shape_template_catalogue()
  c("low_contrast", names(cat$labels), "unmatched")
}

ibi_shape_display_labels <- function() {
  cat <- ibi_shape_template_catalogue()
  c(
    low_contrast = "Low contrast",
    cat$labels,
    unmatched = "Unmatched"
  )
}

ibi_shape_fill_colours <- function() {
  c(
    low_contrast = "grey85",
    lengthen_beat1 = "#1B9E77",
    lengthen_1_3 = "#66A61E",
    lengthen_beat2 = "#A6D854",
    lengthen_beat3 = "#7570B3",
    lengthen_beat4 = "#E7298A",
    hurry_beat1 = "#D95F02",
    hurry_1_3 = "#E6AB02",
    hurry_beat4 = "#A6761D",
    rit_through_bar = "#386CB0",
    accel_through_bar = "#F0027F",
    unmatched = "grey50"
  )
}

unit_rows <- function(m) {
  nrm <- sqrt(rowSums(m^2))
  m / pmax(nrm, 1e-12)
}

choose_mag_threshold <- function(mag, seed = 1) {
  mag <- mag[is.finite(mag) & mag >= 0]
  if (length(mag) < 8 || length(unique(round(mag, 6))) < 4) {
    return(stats::median(mag, na.rm = TRUE))
  }
  set.seed(seed)
  km <- stats::kmeans(log1p(mag), centers = 2, nstart = 25)
  centres_mag <- sort(expm1(as.numeric(km$centers)))
  mean(centres_mag)
}

assign_ibi_shape_templates <- function(
    x,
    min_cosine = 0.7,
    min_margin = 0.05,
    mag_threshold = NULL
) {
  mag <- sqrt(rowSums(x^2))
  if (is.null(mag_threshold) || !is.finite(mag_threshold)) {
    mag_threshold <- choose_mag_threshold(mag)
  }
  cat <- ibi_shape_template_catalogue()
  templates <- unit_rows(cat$matrix)
  x_u <- unit_rows(x)
  sims <- x_u %*% t(templates)
  best_idx <- max.col(sims, ties.method = "first")
  best_id <- rownames(templates)[best_idx]
  best_cos <- sims[cbind(seq_len(nrow(sims)), best_idx)]
  second_cos <- apply(sims, 1, function(r) sort(r, decreasing = TRUE)[[2]])
  margin <- best_cos - second_cos
  is_low <- mag <= mag_threshold
  is_match <- !is_low & best_cos >= min_cosine & margin >= min_margin
  shape_id <- rep("unmatched", nrow(x))
  shape_id[is_low] <- "low_contrast"
  shape_id[is_match] <- best_id[is_match]
  shape_id <- factor(shape_id, levels = ibi_shape_label_levels())

  sims_df <- as_tibble(sims, .name_repair = "minimal")
  names(sims_df) <- paste0("cos_", colnames(sims))

  list(
    mag = mag,
    mag_threshold = mag_threshold,
    min_cosine = min_cosine,
    min_margin = min_margin,
    best_id = best_id,
    best_cos = best_cos,
    second_cos = second_cos,
    margin = margin,
    shape_id = shape_id,
    sims = sims_df
  )
}

plot_ibi_shape_catalogue <- function() {
  cat <- ibi_shape_template_catalogue()
  fills <- ibi_shape_fill_colours()
  unit_rows(cat$matrix) %>%
    as_tibble(rownames = "shape_id") %>%
    mutate(label = unname(cat$labels[shape_id])) %>%
    pivot_longer(starts_with("beat_"), names_to = "beat", values_to = "rel_tempo") %>%
    mutate(
      beat = as.integer(gsub("beat_", "", beat)),
      label = factor(label, levels = unname(cat$labels))
    ) %>%
    ggplot(aes(x = beat, y = rel_tempo, colour = shape_id, group = shape_id)) +
    geom_hline(yintercept = 0, colour = "grey80", linewidth = 0.3) +
    geom_line(linewidth = 0.9) +
    geom_point(size = 1.6) +
    scale_x_continuous(breaks = 1:4, limits = c(1, 4)) +
    scale_colour_manual(values = fills, guide = "none") +
    facet_wrap(~ label, ncol = 2) +
    labs(
      x = "Beat",
      y = "Template (unit relative tempo)",
      title = "IBI shape templates",
      subtitle = "Negative = slower / lengthened beat; positive = faster / hurried beat"
    )
}

run_ibi_shape_templates_for_organ <- function(
    spec,
    bars_organ,
    organ_code,
    min_cosine = 0.7,
    min_margin = 0.05
) {
  x <- bars_organ$x
  df_bars_organ <- bars_organ$df_bars_organ
  piece_label <- spec$label
  assigned <- assign_ibi_shape_templates(
    x,
    min_cosine = min_cosine,
    min_margin = min_margin
  )

  df_bars_organ$profile_mag <- assigned$mag
  df_bars_organ$shape_id <- assigned$shape_id
  df_bars_organ$shape_best_id <- assigned$best_id
  df_bars_organ$shape_best_cos <- assigned$best_cos
  df_bars_organ$shape_margin <- assigned$margin
  df_bars_organ <- bind_cols(df_bars_organ, assigned$sims)

  n_low <- sum(df_bars_organ$shape_id == "low_contrast")
  n_unmatched <- sum(df_bars_organ$shape_id == "unmatched")
  n_matched <- nrow(df_bars_organ) - n_low - n_unmatched
  message(
    piece_label, " organ ", organ_code,
    ": mag_threshold=", signif(assigned$mag_threshold, 3),
    ", low_contrast=", n_low,
    " (", sprintf("%.1f", 100 * n_low / nrow(df_bars_organ)), "%)",
    ", templates=", n_matched,
    " (", sprintf("%.1f", 100 * n_matched / nrow(df_bars_organ)), "%)",
    ", unmatched=", n_unmatched,
    " (", sprintf("%.1f", 100 * n_unmatched / nrow(df_bars_organ)), "%)"
  )

  display <- ibi_shape_display_labels()
  fills <- ibi_shape_fill_colours()
  present <- levels(droplevels(df_bars_organ$shape_id))
  df_bars_organ$shape_label <- factor(
    unname(display[as.character(df_bars_organ$shape_id)]),
    levels = unname(display[present])
  )
  fill_present <- fills[present]
  names(fill_present) <- unname(display[present])

  plot_mag <- tibble(mag = assigned$mag) %>%
    ggplot(aes(x = mag)) +
    geom_histogram(bins = 40, fill = "grey70", colour = "grey30") +
    geom_vline(xintercept = assigned$mag_threshold, colour = "firebrick", linetype = "dashed") +
    labs(
      x = "Profile magnitude (relative BPM)",
      y = "Bars",
      title = paste0(piece_label, " organ ", organ_code, ": magnitude split"),
      subtitle = paste0("Threshold = ", signif(assigned$mag_threshold, 3), " (2-means on log magnitude)")
    )
  print(plot_mag)
  ggsave_fig(
    output_fig("IBI", paste0(piece_label, "_shape_templates_mag_organ", organ_code, "_all_takes.png")),
    plot_mag,
    width = 5.5,
    height = 3.2,
    scale = 1.5
  )

  mean_profiles <-
    df_bars_organ %>%
    group_by(shape_id, shape_label) %>%
    summarise(
      across(starts_with("beat_"), ~ mean(.x, na.rm = TRUE)),
      n = n(),
      .groups = "drop"
    ) %>%
    pivot_longer(starts_with("beat_"), names_to = "beat", values_to = "rel_tempo") %>%
    mutate(beat = as.integer(gsub("beat_", "", beat)))

  plot_centres <-
    ggplot(mean_profiles, aes(x = beat, y = rel_tempo, colour = shape_label, group = shape_label)) +
    geom_hline(yintercept = 0, colour = "grey80", linewidth = 0.3) +
    geom_line() +
    geom_point() +
    scale_x_continuous(breaks = 1:4, limits = c(1, 4)) +
    scale_colour_manual(values = fill_present, guide = "none") +
    facet_wrap(~ shape_label, ncol = 2) +
    labs(
      x = "Beat",
      y = "Relative tempo (BPM - bar mean)",
      title = paste0(piece_label, " organ ", organ_code, " all takes: mean profiles by shape")
    )
  print(plot_centres)
  n_lab <- nlevels(df_bars_organ$shape_label)
  ggsave_fig(
    output_fig("IBI", paste0(piece_label, "_shape_templates_centres_organ", organ_code, "_all_takes.png")),
    plot_centres,
    width = 6,
    height = max(4, 1.5 * ceiling(n_lab / 2)),
    scale = 1.5
  )

  plot_layered <-
    df_bars_organ %>%
    mutate(bar_id = paste(performance, bar_number, sep = "_")) %>%
    select(starts_with("beat_"), bar_id, shape_label) %>%
    pivot_longer(starts_with("beat_"), names_to = "beat", values_to = "rel_tempo") %>%
    mutate(beat = as.integer(gsub("beat_", "", beat))) %>%
    ggplot(aes(beat, rel_tempo, group = bar_id, colour = shape_label)) +
    geom_line(alpha = 0.35) +
    scale_x_continuous(breaks = 1:4, limits = c(1, 4)) +
    scale_colour_manual(values = fill_present, guide = "none") +
    facet_wrap(~ shape_label, ncol = 2) +
    labs(
      x = "Beat",
      y = "Relative tempo (BPM - bar mean)",
      title = paste0(piece_label, " organ ", organ_code, " all takes: layered shapes")
    )
  print(plot_layered)
  ggsave_fig(
    output_fig("IBI", paste0(piece_label, "_shape_templates_layered_organ", organ_code, "_all_takes.png")),
    plot_layered,
    width = 6,
    height = max(4, 1.6 * ceiling(n_lab / 2)),
    scale = 1.5
  )

  plot_by_performer <-
    df_bars_organ %>%
    count(performer, shape_label) %>%
    ggplot(aes(x = performer, y = n, fill = shape_label)) +
    geom_bar(stat = "identity", colour = "black", width = 0.85) +
    scale_fill_manual(values = fill_present, name = "Shape") +
    labs(
      x = "Performer",
      y = "Bars",
      title = paste0(piece_label, " organ ", organ_code, " all takes: shapes by performer")
    ) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  print(plot_by_performer)
  ggsave_fig(
    output_fig("IBI", paste0(piece_label, "_shape_templates_by_performer_organ", organ_code, "_all_takes.png")),
    plot_by_performer,
    width = 15,
    height = 4,
    scale = 1.5
  )

  plot_share <-
    df_bars_organ %>%
    count(shape_label) %>%
    mutate(pct = 100 * n / sum(n)) %>%
    ggplot(aes(x = reorder(shape_label, pct), y = pct, fill = shape_label)) +
    geom_col(colour = "black") +
    coord_flip() +
    scale_fill_manual(values = fill_present, guide = "none") +
    labs(
      x = NULL,
      y = "Percent of bars",
      title = paste0(piece_label, " organ ", organ_code, " all takes: shape shares")
    )
  print(plot_share)
  ggsave_fig(
    output_fig("IBI", paste0(piece_label, "_shape_templates_share_organ", organ_code, "_all_takes.png")),
    plot_share,
    width = 6.5,
    height = 4,
    scale = 1.5
  )

  list(
    organ = organ_code,
    df_bars = df_bars_organ,
    mag_threshold = assigned$mag_threshold,
    min_cosine = min_cosine,
    min_margin = min_margin,
    n_low = n_low,
    n_matched = n_matched,
    n_unmatched = n_unmatched
  )
}
