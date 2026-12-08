fig_submission_heatmaps_targets <- list( # nolint: object_length_linter.
  # Prepare submission presence/absence data
  tar_target(
    name = submission_presence_data,
    command = prepare_submission_data(
      all_model_outputs_for_heatmap,
      location_data,
      nowcast_dates
    )
  ),
  # Create per-model heatmap figure
  tar_target(
    name = fig_submission_heatmaps_by_model,
    command = create_per_model_heatmap_fig(
      submission_presence_data,
      seq_counts_by_loc,
      plot_components(),
      rescored = distinct(catamaran_rescored, model_id, location, nowcast_date)
    )
  ),
  # Create summary heatmap figure
  tar_target(
    name = fig_submission_heatmaps_summary,
    command = create_summary_heatmap_figure(
      submission_presence_data,
      seq_counts_by_loc,
      plot_components()
    )
  ),
  # Heatmap of clades modelled over time, against when each clade was first
  # in a released Nextclade dataset
  tar_target(
    name = clade_heatmap_data,
    command = prepare_clade_heatmap_data(
      modelled_clades_by_date,
      nextclade_dataset_clades,
      nextclade_dataset_releases,
      nextstrain_clade_parents
    )
  ),
  tar_target(
    name = fig_clade_heatmap,
    command = plot_clade_heatmap(clade_heatmap_data, plot_components()),
    format = "rds"
  ),
  # Prepare evaluation sequence count data
  tar_target(
    name = eval_sequence_counts_data,
    command = prepare_eval_sequence_data(clean_variant_data_eval_all)
  ),
  # Create heatmap
  tar_target(
    name = fig_eval_sequence_heatmap,
    command = plot_eval_sequence_heatmap(
      eval_sequence_counts_data,
      seq_counts_by_loc,
      plot_components()
    )
  )
)
