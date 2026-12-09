#' Prepare submission presence/absence data
#'
#' @param all_model_outputs Full model outputs across all dates and locations
#' @param location_data Location metadata
#' @param nowcast_dates All nowcast dates to include
#'
#' @returns Data frame with presence/absence indicator for each
#'   model-location-nowcast_date combination
#' @autoglobal
prepare_submission_data <- function(all_model_outputs,
                                    location_data,
                                    nowcast_dates) {
  # Create complete grid of all combinations
  # Convert nowcast_dates to Date to match all_model_outputs
  all_combinations <- expand.grid(
    model_id = unique(all_model_outputs$model_id),
    location = location_data$abbreviation,
    nowcast_date = ymd(nowcast_dates),
    stringsAsFactors = FALSE
  )

  # Identify which combinations actually have submissions
  actual_submissions <- all_model_outputs |>
    distinct(model_id, location, nowcast_date) |>
    mutate(submitted = TRUE)

  # Join and fill missing with FALSE
  submission_status <- all_combinations |>
    left_join(actual_submissions,
      by = c("model_id", "location", "nowcast_date")
    ) |>
    mutate(submitted = replace_na(submitted, FALSE))

  return(submission_status)
}

#' Plot submission heatmap for a single model
#'
#' @param submission_data Prepared submission status data
#' @param model_id Model ID to plot
#' @param plot_components List containing theme and color information
#' @param rescored Optional data frame with columns model_id, location and
#'   nowcast_date: submissions that failed Hub scoring and were scored for
#'   this analysis (#150). Their tiles are outlined in black.
#'
#' @returns ggplot2 object
#' @autoglobal
plot_model_submission_heatmap <- function(submission_data,
                                          seq_counts_by_loc,
                                          model_id,
                                          plot_components,
                                          rescored = NULL) {
  location_order <- seq_counts_by_loc |>
    arrange(desc(total_seq), location) |>
    pull(location)

  model_data <- filter(
    submission_data,
    model_id == !!model_id, location != "US"
  ) |>
    left_join(seq_counts_by_loc) |>
    mutate(location = factor(location, location_order))

  model_color <- plot_components$model_colors[model_id]

  p <- ggplot(model_data, aes(
    x = nowcast_date, y = location,
    fill = submitted
  )) +
    geom_tile(color = "white", linewidth = 0.5) +
    scale_fill_manual(
      values = setNames(c(model_color, "gray90"), c(TRUE, FALSE)),
      labels = c("TRUE" = "Submitted", "FALSE" = "Not submitted"),
      name = "Status"
    ) +
    # Label each nowcast date (Wednesdays); weekly breaks fall on Mondays
    scale_x_date(
      breaks = sort(unique(model_data$nowcast_date)),
      date_labels = "%d %b %Y"
    )
  rescored_tiles <- model_data[0, ]
  if (!is.null(rescored)) {
    rescored_tiles <- semi_join(
      model_data, rescored,
      by = c("model_id", "location", "nowcast_date")
    )
  }
  if (nrow(rescored_tiles) > 0) {
    p <- p +
      geom_tile(
        data = rescored_tiles,
        aes(colour = "Failed Hub scoring;\nscored in this analysis"),
        fill = NA, linewidth = 0.6, width = 6, height = 0.9
      ) +
      scale_colour_manual(values = "black", name = NULL)
  }
  p <- p +
    labs(
      title = model_id,
      x = "Nowcast Date",
      y = "Location"
    ) +
    get_plot_theme(dates = TRUE) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
      axis.text.y = element_text(size = 6),
      legend.position = "bottom"
    )
  return(p)
}

#' Plot summary heatmap across all models
#'
#' @param submission_data Prepared submission status data
#' @param plot_components List containing theme and color information
#'
#' @returns ggplot2 object
#' @autoglobal
plot_submission_summary <- function(submission_data,
                                    seq_counts_by_loc,
                                    plot_components) {
  location_order <- seq_counts_by_loc |>
    arrange(desc(total_seq), location) |>
    pull(location)

  summary_data <- submission_data |>
    filter(location != "US") |>
    group_by(location, nowcast_date) |>
    summarise(n_models = sum(submitted), .groups = "drop") |>
    left_join(seq_counts_by_loc) |>
    mutate(
      location = factor(location, location_order),
      n_models = factor(n_models)
    )

  p <- ggplot(summary_data, aes(
    x = nowcast_date, y = location,
    fill = n_models
  )) +
    geom_tile(color = "white", linewidth = 0.5) +
    scale_fill_viridis_d(
      option = "viridis",
      name = "Number of\nModels"
    ) +
    # Label each nowcast date (Wednesdays); weekly breaks fall on Mondays
    scale_x_date(
      breaks = sort(unique(summary_data$nowcast_date)),
      date_labels = "%d %b %Y"
    ) +
    labs(
      title = "All Models Summary",
      x = "Nowcast Date",
      y = "Location"
    ) +
    get_plot_theme(dates = TRUE) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
      axis.text.y = element_text(size = 6),
      legend.position = "bottom"
    )
  return(p)
}

#' Create per-model submission heatmap figure
#'
#' @param submission_data Prepared submission status data
#' @param plot_components List containing theme and color information
#' @param output_fp Character string indicating directory to save file
#' @param plot_name Character string indicating name of plot
#' @inheritParams plot_model_submission_heatmap
#'
#' @returns Combined patchwork plot of all per-model heatmaps
#' @autoglobal
create_per_model_heatmap_fig <- function(submission_data,
                                         seq_counts_by_loc,
                                         plot_components,
                                         output_fp = file.path(
                                           "output",
                                           "figs",
                                           "metadata",
                                           "supp"
                                         ),
                                         plot_name = "submission_heatmap_by_model", # nolint
                                         rescored = NULL) {
  # Get all unique models
  model_ids <- unique(submission_data$model_id)

  # Create per-model plots
  model_plots <- lapply(model_ids, function(mid) {
    return(plot_model_submission_heatmap(
      submission_data,
      seq_counts_by_loc,
      mid,
      plot_components,
      rescored = rescored
    ))
  })

  combined <- wrap_plots(model_plots, ncol = 2) +
    plot_annotation(
      title = "Model submission status by location and nowcast date"
    )
  dir.create(output_fp, recursive = TRUE, showWarnings = FALSE)
  ggsave(
    filename = file.path(output_fp, glue::glue("{plot_name}.png")),
    plot = combined,
    width = 16,
    height = 20,
    dpi = 300
  )

  return(combined)
}

#' Create summary submission heatmap figure
#'
#' @param submission_data Prepared submission status data
#' @param plot_components List containing theme and color information
#' @inheritParams create_per_model_heatmap_fig
#'
#' @returns ggplot2 object showing summary across all models
#' @autoglobal
create_summary_heatmap_figure <- function(submission_data,
                                          seq_counts_by_loc,
                                          plot_components,
                                          output_fp = file.path(
                                            "output",
                                            "figs",
                                            "metadata",
                                            "supp"
                                          ),
                                          plot_name = "submission_heatmap_summary") { # nolint
  summary_plot <- plot_submission_summary(
    submission_data,
    seq_counts_by_loc,
    plot_components
  )
  dir.create(output_fp, recursive = TRUE, showWarnings = FALSE)
  ggsave(
    filename = file.path(output_fp, glue::glue("{plot_name}.png")),
    plot = summary_plot,
    width = 10,
    height = 8,
    dpi = 300
  )
  return(summary_plot)
}
#' Prepare evaluation sequence count data
#'
#' @param clean_variant_data_for_eval Cleaned evaluation variant data
#'
#' @returns Data frame with total sequences by nowcast_date and location
#' @autoglobal
prepare_eval_sequence_data <- function(clean_variant_data_for_eval) {
  # Aggregate sequences by nowcast_date and location
  # Sum across all clades and target dates
  sequence_counts <- clean_variant_data_for_eval |>
    mutate(nowcast_date = ymd(nowcast_date)) |>
    group_by(nowcast_date, location) |>
    summarise(total_sequences = sum(sequences, na.rm = TRUE), .groups = "drop")

  return(sequence_counts)
}

#' Plot evaluation sequence heatmap
#'
#' @param sequence_data Prepared sequence count data
#' @param plot_components List containing theme and color information
#' @inheritParams create_per_model_heatmap_fig
#'
#' @returns ggplot2 object
#' @autoglobal
plot_eval_sequence_heatmap <- function(sequence_data,
                                       seq_counts_by_loc,
                                       plot_components,
                                       output_fp = file.path(
                                         "output",
                                         "figs",
                                         "metadata",
                                         "supp"
                                       ),
                                       plot_name = "eval_sequence_counts_heatmap") { # nolint
  # Filter out US
  sequence_data <- filter(sequence_data, location != "US")

  location_order <- seq_counts_by_loc |>
    arrange(desc(total_seq), location) |>
    pull(location)
  # Replace 0 with NA for gray display
  sequence_data <- mutate(sequence_data,
    total_sequences = ifelse(total_sequences == 0, NA, total_sequences)
  ) |>
    left_join(seq_counts_by_loc) |>
    mutate(location = factor(location, levels = location_order))

  p <- ggplot(sequence_data, aes(
    x = nowcast_date, y = location,
    fill = total_sequences
  )) +
    geom_tile(color = "white", linewidth = 0.5) +
    scale_fill_viridis_c(
      option = "viridis",
      trans = "log10", # Log scale
      na.value = "gray90", # Gray for missing/zero sequences
      name = "Sequence\nCounts\n(log scale)",
      labels = scales::comma
    ) +
    # Label each nowcast date (Wednesdays); weekly breaks fall on Mondays
    scale_x_date(
      breaks = sort(unique(sequence_data$nowcast_date)),
      date_labels = "%d %b %Y"
    ) +
    labs(
      title = "Evaluation Sequence Counts by Location and Nowcast Date",
      x = "Nowcast Date",
      y = "Location"
    ) +
    get_plot_theme(dates = TRUE) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
      axis.text.y = element_text(size = 6),
      legend.position = "right"
    )

  dir.create(output_fp, recursive = TRUE, showWarnings = FALSE)
  ggsave(
    filename = file.path(output_fp, glue::glue("{plot_name}.png")),
    plot = p,
    width = 10,
    height = 8,
    dpi = 300
  )
  return(p)
}

#' Prepare data for the heatmap of clades modelled over time
#'
#' For each nowcast date, classifies each clade the Hub modelled at any point
#' in the period as modelled by the Hub, in a released Nextclade dataset but
#' not modelled, or not yet in any released Nextclade dataset. A clade counts
#' as in the Nextclade dataset from the date of the first release that
#' includes it, whether or not the Hub was yet using that release.
#'
#' @param modelled_clades Data.frame from `get_modelled_clades_by_date()`.
#' @param dataset_clades Data.frame from `get_nextclade_dataset_clades()`.
#' @param dataset_releases Data.frame from
#'   `get_nextclade_dataset_releases()`.
#' @param clade_parents Data.frame from `get_nextstrain_clade_parents()`.
#'
#' @returns Data.frame with one row per nowcast date and clade and columns
#'   nowcast_date, clade (factor), status (factor), first_modelled
#'   (logical, TRUE on the first nowcast date the clade was modelled, for
#'   clades first modelled after the first nowcast date) and parent (the
#'   clade's Nextstrain parent for clades first released during the period,
#'   NA otherwise).
#' @importFrom dplyr ungroup
#' @autoglobal
prepare_clade_heatmap_data <- function(modelled_clades,
                                       dataset_clades,
                                       dataset_releases,
                                       clade_parents) {
  hub_categories <- c("recombinant", "other")
  clades <- unique(modelled_clades$clade)
  clade_levels <- c(
    sort(setdiff(clades, hub_categories)),
    intersect(hub_categories, clades)
  )
  # First release including each clade. "other" is a Hub category, not a
  # Nextstrain clade, so is never in the dataset; treat it as always there
  first_release <- inner_join(
    dataset_clades, dataset_releases,
    by = "dataset_version"
  ) |>
    group_by(clade) |>
    summarise(first_released = min(released), .groups = "drop") |>
    bind_rows(data.frame(
      clade = "other", first_released = min(dataset_releases$released),
      stringsAsFactors = FALSE
    ))
  modelled <- modelled_clades |>
    select(nowcast_date, clade) |>
    mutate(modelled = TRUE)

  tidyr::expand_grid(
    nowcast_date = sort(unique(modelled_clades$nowcast_date)),
    clade = clade_levels
  ) |>
    left_join(first_release, by = "clade") |>
    left_join(clade_parents, by = "clade") |>
    left_join(modelled, by = c("nowcast_date", "clade")) |>
    mutate(
      status = case_when(
        !is.na(modelled) ~ "Modelled by the Hub",
        !is.na(first_released) & first_released <= nowcast_date ~
          "In Nextclade dataset, not modelled",
        .default = "Not yet in Nextclade dataset"
      ),
      status = factor(status, levels = c(
        "Not yet in Nextclade dataset",
        "In Nextclade dataset, not modelled",
        "Modelled by the Hub"
      )),
      clade = factor(clade, levels = clade_levels)
    ) |>
    group_by(clade) |>
    mutate(
      first_modelled = !is.na(modelled) &
        nowcast_date == suppressWarnings(min(nowcast_date[!is.na(modelled)]))
    ) |>
    ungroup() |>
    # Clades modelled on the first nowcast date were already modelled before
    # the assessment period, so their first nowcast date modelled is unknown
    mutate(
      first_modelled = first_modelled & nowcast_date > min(nowcast_date),
      # Parent shown only for clades first released during the period
      parent = ifelse(
        first_released > min(nowcast_date), parent, NA_character_
      )
    ) |>
    select(nowcast_date, clade, status, first_modelled, parent)
}

#' Plot the heatmap of clades modelled over time
#'
#' Tiles for modelled clades are coloured by the clade colours used in the
#' other figures (gray if a clade has no colour); tiles for clades not
#' modelled are light gray if the clade was in a released Nextclade dataset
#' and white otherwise.
#'
#' @param clade_heatmap_data Data.frame from `prepare_clade_heatmap_data()`.
#' @param plot_components List containing theme and color information.
#' @param output_fp Character string indicating directory to save figure.
#' @param plot_name Character string indicating name of plot.
#'
#' @importFrom ggplot2 scale_linetype_manual scale_y_discrete
#' @returns ggplot2 object
#' @autoglobal
plot_clade_heatmap <- function(clade_heatmap_data,
                               plot_components,
                               output_fp = file.path(
                                 "output", "figs", "metadata", "supp"
                               ),
                               plot_name = "clades_modelled_heatmap") {
  clades <- levels(clade_heatmap_data$clade)
  parents <- distinct(clade_heatmap_data, clade, parent)
  parents <- stats::setNames(parents$parent, as.character(parents$clade))
  clade_labels <- ifelse(
    is.na(parents[clades]), clades,
    paste0(clades, " (from ", parents[clades], ")")
  )
  names(clade_labels) <- clades
  clade_colors <- plot_components$clade_colors[clades]
  clade_colors[is.na(clade_colors)] <- "gray50"
  names(clade_colors) <- clades
  status_colors <- c(
    "Not yet in Nextclade dataset" = "white",
    "In Nextclade dataset, not modelled" = "gray90"
  )
  clade_heatmap_data <- mutate(
    clade_heatmap_data,
    fill_key = ifelse(
      status == "Modelled by the Hub",
      as.character(clade), as.character(status)
    ),
    # First clade at the top
    clade = factor(clade, levels = rev(clades))
  )

  p <- ggplot(clade_heatmap_data, aes(x = nowcast_date, y = clade)) +
    # Width set explicitly (one week): the outline layer has one tile per
    # clade, so ggplot cannot infer it from the spacing of the dates
    geom_tile(
      aes(fill = fill_key),
      width = 7, color = "gray70", linewidth = 0.3
    ) +
    geom_tile(
      data = filter(clade_heatmap_data, first_modelled),
      aes(linetype = "First nowcast date modelled"),
      width = 7, fill = NA, color = "black", linewidth = 0.6
    ) +
    scale_fill_manual(
      values = c(clade_colors, status_colors),
      breaks = names(status_colors),
      name = NULL
    ) +
    scale_linetype_manual(values = "solid", name = NULL) +
    scale_y_discrete(labels = clade_labels) +
    # Label each nowcast date (Wednesdays); weekly breaks fall on Mondays
    scale_x_date(
      breaks = sort(unique(clade_heatmap_data$nowcast_date)),
      date_labels = "%d %b %Y",
      expand = c(0, 0)
    ) +
    guides(
      fill = guide_legend(
        order = 1, override.aes = list(color = "gray70")
      ),
      linetype = guide_legend(
        order = 2, override.aes = list(fill = "white")
      )
    ) +
    labs(x = "Nowcast date", y = "Clade") +
    get_plot_theme() +
    theme(
      panel.grid = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
      legend.position = "bottom"
    )

  dir.create(output_fp, recursive = TRUE, showWarnings = FALSE)
  ggsave(
    filename = file.path(output_fp, glue::glue("{plot_name}.png")),
    plot = p,
    width = 10,
    height = 5,
    dpi = 300
  )
  return(p)
}
