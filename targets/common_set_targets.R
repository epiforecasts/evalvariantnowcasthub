# Secondary common-set analysis (Reviewer 2)-------------------------------
# The main analysis compares each pair of models on the forecast units both
# scored. Here every model in a set is scored on the identical units (those
# scored by all of them), so mean scores can be compared directly. Ratios
# to the Hub-baseline's mean score get Bonferroni simultaneous 95% CIs from
# the same moving block bootstrap of nowcast dates as the main analysis.
common_set_targets <- list(
  tar_target(
    name = table_common_set,
    command = bind_rows(
      get_common_set_comparison(
        scores = su_scores_ep,
        models = c(
          "Hub-baseline", "UMass-HMLR", "UGA-multicast",
          "LANL-CovTransformer"
        ),
        score_type = "brier_score",
        boot_dates = boot_dates,
        alpha = ci_alpha,
        region = "US excluding CA"
      ),
      get_common_set_comparison(
        scores = su_scores_ep,
        models = c("Hub-baseline", "UMass-HMLR", "UGA-multicast"),
        score_type = "energy_score",
        boot_dates = boot_dates,
        alpha = ci_alpha,
        region = "US excluding CA"
      ),
      # CADPH-CATaMaran submitted on only 9 nowcast dates, so the California
      # Brier score set is reported without and with it.
      get_common_set_comparison(
        scores = su_scores_ca,
        models = c(
          "Hub-baseline", "UMass-HMLR", "UGA-multicast",
          "LANL-CovTransformer", "CADPH-CATaLog"
        ),
        score_type = "brier_score",
        boot_dates = boot_dates,
        alpha = ci_alpha,
        region = "CA"
      ),
      get_common_set_comparison(
        scores = su_scores_ca,
        models = c(
          "Hub-baseline", "UMass-HMLR", "UGA-multicast",
          "LANL-CovTransformer", "CADPH-CATaLog", "CADPH-CATaMaran"
        ),
        score_type = "brier_score",
        boot_dates = boot_dates,
        alpha = ci_alpha,
        region = "CA"
      ),
      get_common_set_comparison(
        scores = su_scores_ca,
        models = c("Hub-baseline", "UMass-HMLR", "UGA-multicast"),
        score_type = "energy_score",
        boot_dates = boot_dates,
        alpha = ci_alpha,
        region = "CA"
      )
    )
  ),
  tar_target(
    name = csv_common_set,
    command = save_table_csv(table_common_set, "common_set_mean_scores"),
    format = "file"
  )
)
