# Figures separating nowcast dates with a retrospective and a real-time
# Hub-baseline (#142). Hub-baseline submissions for nowcast dates before
# 2 April 2025 were created retrospectively, using only the data snapshots
# that would have been available as of each nowcast date.
fig_baseline_period_targets <- list(
  tar_target(
    name = baseline_realtime_start,
    command = as.Date("2025-04-02"),
    format = "rds"
  ),
  # Scores by nowcast date (Fig. 8), with the retrospective-baseline period
  # shaded. Panels are those of by_nowcast_date_fig; only the top row is
  # labelled.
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
        add_baseline_period_shading(
          panels[[i]],
          realtime_start = baseline_realtime_start,
          label = i <= 2
        )
      })
      get_scores_by_nowcast_date(
        a = shaded[[1]], b = shaded[[2]], c = shaded[[3]], d = shaded[[4]],
        e = shaded[[5]], f = shaded[[6]], g = shaded[[7]], h = shaded[[8]],
        i = shaded[[9]], j = shaded[[10]], k = shaded[[11]], l = shaded[[12]],
        plot_name = "by_nowcast_date_baseline_period"
      )
    },
    format = "rds"
  )
)
