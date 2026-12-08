load_data_targets <- list(
  # "Final" variant data
  tar_target(
    name = raw_variant_data,
    command = open_zip(raw_variant_data_ns_url)
  ),
  # Variant data available as of the nowcast date
  tar_target(
    name = variant_data_as_of_nowcast_date,
    command = get_target_data(
      hub_path = hub_path,
      nowcast_dates = nowcast_date_for_vis,
      states = states_for_vis
    )
  ),
  # Variant data for evaluation
  tar_target(
    name = variant_data_for_evaluation,
    command = get_oracle_output(
      hub_path = hub_path,
      nowcast_dates = nowcast_date_for_vis,
      states = states_for_vis
    )
  ),
  tar_target(
    name = variant_data_for_eval_mult_nowcasts,
    command = get_oracle_output(
      hub_path = hub_path,
      nowcast_dates = nowcast_date_range_to_zoom,
      states = states_for_vis
    )
  ),
  # Variant data for evaluation (all dates and locations)
  tar_target(
    name = variant_data_eval_all,
    command = get_oracle_output(
      hub_path = hub_path,
      nowcast_dates = nowcast_dates,
      states = location_data$abbreviation
    )
  ),
  # Number of sequences available within the nowcast horizon
  tar_target(
    name = seq_counts_by_date_us,
    command = get_target_data( # nolint
      hub_path = hub_path,
      nowcast_dates = nowcast_dates,
      states = NULL
    ) |> mutate(horizon = target_date - nowcast_date) |> # nolint
      filter(horizon >= -31, location != "CA") |>
      group_by(nowcast_date) |>
      summarise(total_sequences = sum(observation))
  ),
  tar_target(
    name = seq_counts_by_date_ca,
    command = get_target_data( # nolint
      hub_path = hub_path,
      nowcast_dates = nowcast_dates,
      states = "CA"
    ) |> mutate(horizon = target_date - nowcast_date) |> # nolint
      filter(horizon >= -31, location == "CA") |>
      group_by(nowcast_date) |>
      summarise(total_sequences = sum(observation))
  ),
  # Number of sequences available for evaluation by nowcast date
  tar_target(
    name = seq_counts_by_eval_date_us,
    command = variant_data_eval_all |> # nolint
      filter(location != "CA") |>
      group_by(nowcast_date) |>
      summarise(total_sequences = sum(oracle_value))
  ),
  tar_target(
    name = seq_counts_by_eval_date_ca,
    command = variant_data_eval_all |> # nolint
      filter(location == "CA") |>
      group_by(nowcast_date) |>
      summarise(total_sequences = sum(oracle_value))
  ),
  # Clades
  tar_target(
    name = clade_list,
    command = get_clade_list(
      nowcast_dates,
      clades_by_nowcast_date_dir
    )
  ),
  # Clades modelled on each nowcast date, and the Nextstrain clades in each
  # release of the Nextclade dataset during the period
  tar_target(
    name = modelled_clades_by_date,
    command = get_modelled_clades_by_date(
      nowcast_dates,
      clades_by_nowcast_date_dir
    )
  ),
  tar_target(
    name = nextclade_dataset_releases,
    command = get_nextclade_dataset_releases(nowcast_dates)
  ),
  tar_target(
    name = nextclade_dataset_clades,
    command = get_nextclade_dataset_clades(
      nextclade_dataset_releases$dataset_version
    )
  ),
  tar_target(
    name = nextstrain_clade_parents,
    command = get_nextstrain_clade_parents()
  ),
  tar_target(
    name = clades_w_display_name,
    command = get_clade_display_name()
  ),
  # Location table
  tar_target(
    name = location_data,
    command = read_csv(location_fp) |> select(abbreviation:population)
  ),
  # Model outputs
  tar_target(
    name = raw_selected_model_outputs,
    command = extract_nowcasts(
      nowcast_dates = nowcast_date_for_vis,
      states = states_for_vis,
      bucket_name = nowcast_bucket_name,
      clades_w_display_name = clades_w_display_name
    )
  ),
  # Model outputs for the selected dates
  tar_target(
    name = model_outputs_mult_nowcasts,
    command = extract_nowcasts(
      nowcast_dates = nowcast_date_range_to_zoom,
      states = states_for_vis,
      bucket_name = nowcast_bucket_name,
      clades_w_display_name = clades_w_display_name
    )
  ),
  # All model outputs for heatmap (all dates and locations)
  tar_target(
    name = all_model_outputs_for_heatmap,
    command = extract_nowcasts(
      nowcast_dates = nowcast_dates,
      states = location_data$abbreviation,
      bucket_name = nowcast_bucket_name,
      clades_w_display_name = clades_w_display_name
    )
  ),
  # Hub scores corresponding to the nowcast dates we will evaluate. The
  # `scores` used in the analysis add our rescoring of the CADPH-CATaMaran
  # submissions that failed Hub scoring (#150; targets/hub_rescore_targets.R)
  tar_target(
    name = scores_hub,
    command = read_tsv(scores_fp) |> # nolint
      filter(
        nowcast_date >= min(nowcast_dates),
        nowcast_date <= max(nowcast_dates)
      )
  ),
  # Coverage corresponding to the nowcast dates we will evaluate
  tar_target(
    name = coverage_raw,
    command = arrow::read_parquet(coverage_fp) |> # nolint
      filter(
        nowcast_date >= min(nowcast_dates),
        nowcast_date <= max(nowcast_dates)
      ) |>
      left_join(clades_w_display_name) |>
      mutate(clade = ifelse(!is.na(display_name),
        display_name,
        clade
      )) |>
      select(-display_name)
  )
)
