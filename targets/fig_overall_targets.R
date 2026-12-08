fig_overall_targets <- list(
  # Separate CA scores and other scores
  tar_target(
    name = su_scores_ca,
    command = su_scores_all |> # nolint
      filter(location == "CA")
  ),
  tar_target(
    name = su_scores_ep,
    command = su_scores_all |> # nolint
      filter(location != "CA")
  ),
  tar_target(
    name = coverage_summarised_ca,
    command = coverage_summarised |> # nolint
      filter(location == "CA")
  ),
  tar_target(
    name = coverage_summarised_ep,
    command = coverage_summarised |> # nolint
      filter(location != "CA")
  ),
  # Overlap of scored forecast units for each pair of models, used in the
  # pairwise comparisons behind the overall SRSS
  tar_target(
    name = pairwise_overlap,
    command = bind_rows(
      get_pairwise_overlap(su_scores_ep, region = "US excluding CA"),
      get_pairwise_overlap(su_scores_ca, region = "CA")
    )
  ),
  tar_target(
    name = csv_pairwise_overlap,
    command = save_table_csv(pairwise_overlap, "pairwise_overlap_overall"),
    format = "file"
  ),
  # Overall score figures----------------------------------------------
  # Energy/Brier score on relative/absolute scores overall
  ## US----------------------------
  tar_target(
    name = bar_chart_brier_overall,
    command = get_plot_overall(
      scores_obj = su_scores_ep,
      rel_skill_plot = FALSE,
      score_type = "brier_score",
      title = "US excluding CA"
    )
  ),
  tar_target(
    name = rel_skill_brier_overall,
    command = get_plot_overall(
      scores_obj = su_scores_ep,
      rel_skill_plot = TRUE,
      score_type = "brier_score"
    )
  ),
  tar_target(
    name = bar_chart_energy_overall,
    command = get_plot_overall(
      scores_obj = su_scores_ep,
      rel_skill_plot = FALSE,
      score_type = "energy_score"
    )
  ),
  tar_target(
    name = rel_skill_energy_overall,
    command = get_plot_overall(
      scores_obj = su_scores_ep,
      rel_skill_plot = TRUE,
      score_type = "energy_score"
    )
  ),
  tar_target(
    name = bar_chart_coverage,
    command = get_plot_coverage_overall(coverage_summarised_ep)
  ),
  # Energy/Brier score by horizon
  tar_target(
    name = absolute_brier_horizon,
    command = get_plot_horizon(
      scores_obj = su_scores_ep,
      rel_skill_plot = FALSE,
      score_type = "brier_score",
      title = "US excluding CA"
    )
  ),
  tar_target(
    name = rel_skill_brier_horizon,
    command = get_plot_horizon(
      scores_obj = su_scores_ep,
      rel_skill_plot = TRUE,
      score_type = "brier_score"
    )
  ),
  tar_target(
    name = absolute_energy_horizon,
    command = get_plot_horizon(
      scores_obj = su_scores_ep,
      rel_skill_plot = FALSE,
      score_type = "energy_score"
    )
  ),
  tar_target(
    name = rel_skill_energy_horizon,
    command = get_plot_horizon(
      scores_obj = su_scores_ep,
      rel_skill_plot = TRUE,
      score_type = "energy_score"
    )
  ),
  ## CA-----------------------------------------
  tar_target(
    name = bar_chart_brier_overall_ca,
    command = get_plot_overall(
      scores_obj = su_scores_ca,
      rel_skill_plot = FALSE,
      score_type = "brier_score",
      title = "CA",
      remove_legend = TRUE
    )
  ),
  tar_target(
    name = rel_skill_brier_overall_ca,
    command = get_plot_overall(
      scores_obj = su_scores_ca,
      rel_skill_plot = TRUE,
      score_type = "brier_score",
      remove_legend = FALSE
    )
  ),
  tar_target(
    name = bar_chart_energy_overall_ca,
    command = get_plot_overall(
      scores_obj = su_scores_ca,
      rel_skill_plot = FALSE,
      score_type = "energy_score",
      remove_legend = TRUE
    )
  ),
  tar_target(
    name = rel_skill_energy_overall_ca,
    command = get_plot_overall(
      scores_obj = su_scores_ca,
      rel_skill_plot = TRUE,
      score_type = "energy_score"
    )
  ),
  tar_target(
    name = bar_chart_coverage_ca,
    command = get_plot_coverage_overall(coverage_summarised_ca)
  ),
  # Energy/Brier score by horizon
  tar_target(
    name = absolute_brier_horizon_ca,
    command = get_plot_horizon(
      scores_obj = su_scores_ca,
      rel_skill_plot = FALSE,
      score_type = "brier_score",
      show_legend = TRUE,
      title = "CA"
    )
  ),
  tar_target(
    name = rel_skill_brier_horizon_ca,
    command = get_plot_horizon(
      scores_obj = su_scores_ca,
      rel_skill_plot = TRUE,
      score_type = "brier_score"
    )
  ),
  tar_target(
    name = absolute_energy_horizon_ca,
    command = get_plot_horizon(
      scores_obj = su_scores_ca,
      rel_skill_plot = FALSE,
      score_type = "energy_score",
    ) # nolint
  ),
  tar_target(
    name = rel_skill_energy_horizon_ca,
    command = get_plot_horizon(
      scores_obj = su_scores_ca,
      rel_skill_plot = TRUE,
      score_type = "energy_score"
    )
  ),
  ## Overall
  # Relative skill panels use the same per-panel axes as the version with
  # bootstrap confidence bands (ylim_srss_* in fig_overall_ci_targets.R)
  tar_target(
    name = overall_scores_fig,
    command = get_overall_scores_figure(
      a = bar_chart_brier_overall,
      b = replace_y_axis(
        rel_skill_brier_overall,
        ylim = ylim_srss_brier_ep,
        y_breaks = get_log_breaks(ylim_srss_brier_ep)
      ),
      c = bar_chart_brier_overall_ca,
      d = replace_y_axis(
        rel_skill_brier_overall_ca,
        ylim = ylim_srss_brier_ca,
        y_breaks = get_log_breaks(ylim_srss_brier_ca)
      ),
      e = bar_chart_energy_overall,
      f = replace_y_axis(
        rel_skill_energy_overall,
        ylim = ylim_srss_energy_ep,
        y_breaks = get_log_breaks(ylim_srss_energy_ep)
      ),
      g = bar_chart_energy_overall_ca,
      h = replace_y_axis(
        rel_skill_energy_overall_ca,
        ylim = ylim_srss_energy_ca,
        y_breaks = get_log_breaks(ylim_srss_energy_ca)
      ),
      i = replace_y_axis(
        rel_skill_brier_horizon,
        ylim = ylim_srss_horizon_brier_ep,
        y_breaks = get_log_breaks(ylim_srss_horizon_brier_ep)
      ),
      j = replace_y_axis(
        rel_skill_brier_horizon_ca,
        ylim = ylim_srss_horizon_brier_ca,
        y_breaks = get_log_breaks(ylim_srss_horizon_brier_ca)
      ),
      k = replace_y_axis(
        rel_skill_energy_horizon,
        ylim = ylim_srss_horizon_energy_ep,
        y_breaks = get_log_breaks(ylim_srss_horizon_energy_ep)
      ),
      l = replace_y_axis(
        rel_skill_energy_horizon_ca,
        ylim = ylim_srss_horizon_energy_ca,
        y_breaks = get_log_breaks(ylim_srss_horizon_energy_ca)
      ),
      plot_name = "overall_score_comparison"
    )
  ),


  # Version of the SRSS panels split by Hub-baseline period (#142): overall,
  # retrospective-baseline and real-time-baseline nowcast dates
  tar_target(
    name = overall_scores_baseline_period_fig,
    command = save_baseline_period_figure(
      plots = list(
        get_plot_overall_by_period(
          su_scores_ep, "brier_score",
          title = "US excluding CA"
        ),
        get_plot_overall_by_period(
          su_scores_ca, "brier_score",
          title = "CA", show_model_legend = TRUE
        ),
        get_plot_overall_by_period(su_scores_ep, "energy_score"),
        get_plot_overall_by_period(su_scores_ca, "energy_score"),
        get_plot_horizon_by_period(su_scores_ep, "brier_score"),
        get_plot_horizon_by_period(su_scores_ca, "brier_score"),
        get_plot_horizon_by_period(su_scores_ep, "energy_score"),
        get_plot_horizon_by_period(su_scores_ca, "energy_score")
      ),
      design = "
      AB
      CD
      EF
      GH",
      plot_name = "overall_score_comparison_baseline_period",
      width = 16, height = 15
    ),
    format = "rds"
  ),

  # Supplement absolute score by horizon
  tar_target(
    name = abs_horizon_fig,
    command = get_panel_horizon(
      a = absolute_brier_horizon,
      b = absolute_energy_horizon,
      c = absolute_brier_horizon_ca,
      d = absolute_energy_horizon_ca,
      plot_name = "absolute_scores_by_horizon"
    )
  ),

  # By location -------------------------------
  tar_target(
    name = bar_chart_brier_location,
    command = get_plot_by_location(
      scores_obj = su_scores_all,
      seq_counts_by_loc = seq_counts_by_loc,
      score_type = "brier_score",
      rel_skill_plot = FALSE
    )
  ),
  tar_target(
    name = bar_chart_brier_location_to_save,
    command = get_plot_by_location(
      scores_obj = su_scores_all,
      seq_counts_by_loc = seq_counts_by_loc,
      score_type = "brier_score",
      rel_skill_plot = FALSE,
      remove_legend = FALSE,
      save_fig = TRUE
    )
  ),
  tar_target(
    name = rel_skill_brier_location,
    command = get_plot_by_location(
      scores_obj = su_scores_all,
      seq_counts_by_loc = seq_counts_by_loc,
      score_type = "brier_score",
      rel_skill_plot = TRUE,
      remove_legend = FALSE
    )
  ),
  tar_target(
    name = rel_skill_energy_location,
    command = get_plot_by_location(
      scores_obj = su_scores_all,
      seq_counts_by_loc = seq_counts_by_loc,
      rel_skill_plot = TRUE,
      score_type = "energy_score"
    )
  ),
  tar_target(
    name = bar_chart_energy_location_to_save,
    command = get_plot_by_location(
      scores_obj = su_scores_all,
      seq_counts_by_loc = seq_counts_by_loc,
      rel_skill_plot = FALSE,
      score_type = "energy_score",
      remove_legend = FALSE,
      save_fig = TRUE
    )
  ),
  tar_target(
    name = bar_chart_energy_location,
    command = get_plot_by_location(
      scores_obj = su_scores_all,
      seq_counts_by_loc = seq_counts_by_loc,
      rel_skill_plot = FALSE,
      score_type = "energy_score"
    )
  ),
  # Sequence counts by location
  tar_target(
    name = plot_seq_counts_by_loc,
    command = get_plot_seq_counts_loc(seq_counts_by_loc)
  ),
  tar_target(
    name = by_loc_figure,
    command = get_by_loc_figure(
      a = bar_chart_brier_location,
      b = rel_skill_brier_location,
      c = bar_chart_energy_location,
      d = rel_skill_energy_location,
      e = plot_seq_counts_by_loc,
      plot_name = "by_location"
    )
  ),
  tar_target(
    name = by_loc_figure_sammler,
    command = get_by_loc_figure_smaller(
      # nolint start
      # a = bar_chart_brier_location,
      a = rel_skill_brier_location,
      # c = bar_chart_energy_location,
      # nolint end
      b = rel_skill_energy_location,
      c = plot_seq_counts_by_loc,
      plot_name = "by_location_smaller"
    )
  ),

  # Version of the SRSS panels split by Hub-baseline period (#142)
  tar_target(
    name = by_loc_baseline_period_fig,
    command = save_baseline_period_figure(
      plots = list(
        get_plot_by_location_by_period(
          su_scores_all, seq_counts_by_loc, "brier_score",
          show_model_legend = TRUE
        ),
        get_plot_by_location_by_period(
          su_scores_all, seq_counts_by_loc, "energy_score"
        )
      ),
      design = "
      A
      B",
      plot_name = "by_location_baseline_period",
      width = 16, height = 10
    ),
    format = "rds"
  ),
  # By nowcast date ------------------------------------------------
  ## US ---------------------------------------------
  tar_target(
    name = abs_brier_nowcast_date,
    command = get_plot_by_nowcast_date(
      scores_obj = su_scores_ep,
      score_type = "brier_score",
      rel_skill_plot = FALSE,
      title = "US excluding CA"
    )
  ),
  tar_target(
    name = rel_skill_brier_nowcast_date,
    command = get_plot_by_nowcast_date(
      scores_obj = su_scores_ep,
      score_type = "brier_score",
      rel_skill_plot = TRUE
    )
  ),
  tar_target(
    name = rel_skill_energy_nowcast_date,
    command = get_plot_by_nowcast_date(
      scores_obj = su_scores_ep,
      rel_skill_plot = TRUE,
      score_type = "energy_score"
    )
  ),
  tar_target(
    name = abs_energy_nowcast_date,
    command = get_plot_by_nowcast_date(
      scores_obj = su_scores_ep,
      rel_skill_plot = FALSE,
      score_type = "energy_score"
    )
  ),
  # Sequence counts by nowcast_date
  tar_target(
    name = plot_seq_counts_by_date_us,
    command = get_plot_seq_counts_date(seq_counts_by_date_us)
  ),
  tar_target(
    name = plot_seq_by_eval_date_us,
    command = get_plot_seq_eval_date(seq_counts_by_eval_date_us)
  ),
  ## CA --------------------------------------------------
  tar_target(
    name = plot_seq_counts_by_date_ca,
    command = get_plot_seq_counts_date(seq_counts_by_date_ca)
  ),
  tar_target(
    name = plot_seq_by_eval_date_ca,
    command = get_plot_seq_eval_date(seq_counts_by_eval_date_ca)
  ),
  tar_target(
    name = abs_brier_nowcast_date_ca,
    command = get_plot_by_nowcast_date(
      scores_obj = su_scores_ca,
      score_type = "brier_score",
      rel_skill_plot = FALSE,
      remove_legend = FALSE,
      title = "CA"
    )
  ),
  tar_target(
    name = rel_skill_brier_nowcast_date_ca,
    command = get_plot_by_nowcast_date(
      scores_obj = su_scores_ca,
      score_type = "brier_score",
      rel_skill_plot = TRUE
    )
  ),
  tar_target(
    name = rel_skill_energy_nowcast_date_ca,
    command = get_plot_by_nowcast_date(
      scores_obj = su_scores_ca,
      rel_skill_plot = TRUE,
      score_type = "energy_score"
    )
  ),
  tar_target(
    name = abs_energy_nowcast_date_ca,
    command = get_plot_by_nowcast_date(
      scores_obj = su_scores_ca,
      rel_skill_plot = FALSE,
      score_type = "energy_score"
    )
  ),
  tar_target(
    name = by_nowcast_date_fig,
    command = get_scores_by_nowcast_date(
      a = abs_brier_nowcast_date,
      b = abs_brier_nowcast_date_ca,
      c = rel_skill_brier_nowcast_date,
      d = rel_skill_brier_nowcast_date_ca,
      e = abs_energy_nowcast_date,
      f = abs_energy_nowcast_date_ca,
      g = rel_skill_energy_nowcast_date,
      h = rel_skill_energy_nowcast_date_ca,
      i = plot_seq_counts_by_date_us,
      j = plot_seq_counts_by_date_ca,
      k = plot_seq_by_eval_date_us,
      l = plot_seq_by_eval_date_ca,
      plot_name = "by_nowcast_date"
    )
  ),
  # Version with the retrospective Hub-baseline period shaded (#142)
  tar_target(
    name = by_nowcast_date_baseline_period_fig,
    command = {
      panels <- list(
        abs_brier_nowcast_date, abs_brier_nowcast_date_ca,
        rel_skill_brier_nowcast_date, rel_skill_brier_nowcast_date_ca,
        abs_energy_nowcast_date, abs_energy_nowcast_date_ca,
        rel_skill_energy_nowcast_date, rel_skill_energy_nowcast_date_ca,
        plot_seq_counts_by_date_us, plot_seq_counts_by_date_ca,
        plot_seq_by_eval_date_us, plot_seq_by_eval_date_ca
      )
      shaded <- lapply(seq_along(panels), function(i) {
        add_baseline_period_shading(panels[[i]], show_legend = i == 2)
      })
      get_scores_by_nowcast_date(
        a = shaded[[1]], b = shaded[[2]], c = shaded[[3]], d = shaded[[4]],
        e = shaded[[5]], f = shaded[[6]], g = shaded[[7]], h = shaded[[8]],
        i = shaded[[9]], j = shaded[[10]], k = shaded[[11]], l = shaded[[12]],
        output_fp = file.path("output", "figs", "overall_scores", "supp"),
        plot_name = "by_nowcast_date_baseline_period",
        legend_box = "vertical"
      )
    },
    format = "rds"
  ),

  # Supplemental figures that are related---------------------------------
  ## US excluding CA ---------------------------------------------------------
  tar_target(
    name = plot_avg_overall_rel_skill_brier,
    command = get_plot_avg_rel_skill_overall(
      scores_obj = su_scores_ep,
      seq_counts_by_date_loc = seq_counts_by_date_loc,
      score_type = "brier_score",
      title = "US excluding CA",
      plot_name = "avg_rel_skill_brier"
    )
  ),
  tar_target(
    name = plot_avg_overall_rel_skill_energy,
    command = get_plot_avg_rel_skill_overall(
      scores_obj = su_scores_ep,
      seq_counts_by_date_loc = seq_counts_by_date_loc,
      score_type = "energy_score",
      title = "US excluding CA",
      plot_name = "avg_rel_skill_energy"
    )
  ),
  tar_target(
    name = plot_avg_rel_skill_brier_by_loc,
    command = get_plot_avg_rel_skill_by_loc(
      scores_obj = su_scores_ep,
      seq_counts_by_loc = seq_counts_by_loc,
      score_type = "brier_score",
      plot_name = "avg_rel_skill_brier_loc"
    )
  ),
  tar_target(
    name = plot_avg_rel_skill_brier_by_t,
    command = get_plot_avg_rel_skill_by_t(
      scores_obj = su_scores_ep,
      score_type = "brier_score",
      plot_name = "avg_rel_skill_brier_t"
    )
  ),
  tar_target(
    name = plot_avg_rel_skill_energy_by_loc,
    command = get_plot_avg_rel_skill_by_loc(
      scores_obj = su_scores_ep,
      seq_counts_by_loc = seq_counts_by_loc,
      score_type = "energy_score",
      plot_name = "avg_rel_skill_energy_loc"
    )
  ),
  tar_target(
    name = plot_avg_rel_skill_energy_by_t,
    command = get_plot_avg_rel_skill_by_t(
      scores_obj = su_scores_ep,
      score_type = "energy_score",
      plot_name = "avg_rel_skill_energy_t"
    )
  ),
  ## CA ---------------------------------------------------------
  tar_target(
    name = plot_avg_overall_rel_skill_brier_ca,
    command = get_plot_avg_rel_skill_overall(
      scores_obj = su_scores_ca,
      seq_counts_by_date_loc = seq_counts_by_date_loc,
      score_type = "brier_score",
      title = "CA",
      plot_name = "avg_rel_skill_brier_ca"
    )
  ),
  tar_target(
    name = plot_avg_overall_rel_skill_energy_ca,
    command = get_plot_avg_rel_skill_overall(
      scores_obj = su_scores_ca,
      seq_counts_by_date_loc = seq_counts_by_date_loc,
      score_type = "energy_score",
      title = "CA",
      plot_name = "avg_rel_skill_energy_ca"
    )
  ),
  tar_target(
    name = plot_avg_rel_skill_brier_by_loc_ca,
    command = get_plot_avg_rel_skill_by_loc(
      scores_obj = su_scores_ca,
      seq_counts_by_loc = seq_counts_by_loc,
      score_type = "brier_score",
      plot_name = "avg_rel_skill_brier_loc_ca"
    )
  ),
  tar_target(
    name = plot_avg_rel_skill_brier_by_t_ca,
    command = get_plot_avg_rel_skill_by_t(
      scores_obj = su_scores_ca,
      score_type = "brier_score",
      plot_name = "avg_rel_skill_brier_t_ca"
    )
  ),
  tar_target(
    name = plot_avg_rel_skill_energy_by_loc_ca,
    command = get_plot_avg_rel_skill_by_loc(
      scores_obj = su_scores_ca,
      seq_counts_by_loc = seq_counts_by_loc,
      score_type = "energy_score",
      plot_name = "avg_rel_skill_energy_loc_ca"
    )
  ),
  tar_target(
    name = plot_avg_rel_skill_energy_by_t_ca,
    command = get_plot_avg_rel_skill_by_t(
      scores_obj = su_scores_ca,
      score_type = "energy_score",
      plot_name = "avg_rel_skill_energy_t_ca"
    )
  ),

  # Scaled relative skill heatmap and distribution plots--------
  tar_target(
    name = heatmap_rel_skill_energy_scores,
    command = get_heatmap_rel_skill_by_model(
      scores_obj = su_scores,
      seq_counts_by_date_loc = seq_counts_by_date_loc,
      score_type = "energy_score",
      plot_name = "heatmap_rel_skill_energy"
    )
  ),
  tar_target(
    name = heatmap_rel_skill_brier_scores,
    command = get_heatmap_rel_skill_by_model(
      scores_obj = su_scores,
      seq_counts_by_date_loc = seq_counts_by_date_loc,
      score_type = "brier_score",
      plot_name = "heatmap_rel_skill_brier"
    )
  ),
  tar_target(
    name = distrib_rel_skill_energy_score,
    command = get_distrib_rel_skill_by_model(
      scores_obj = su_scores,
      seq_counts_by_date_loc = seq_counts_by_date_loc,
      score_type = "energy_score",
      plot_name = "distrib_rel_skill_energy"
    )
  ),
  tar_target(
    name = distrib_rel_skill_brier_score,
    command = get_distrib_rel_skill_by_model(
      scores_obj = su_scores,
      seq_counts_by_date_loc = seq_counts_by_date_loc,
      score_type = "brier_score",
      plot_name = "distrib_rel_skill_brier"
    )
  )
)
