#' Restrict scores to the forecast units scored by every model in a set
#'
#' The main analysis compares each pair of models on the forecast units
#' (location, nowcast date and target date) that both scored, so models
#' need not cover the same units. This secondary analysis instead keeps
#' only the units scored by every model in `models`, so that all models are
#' evaluated on an identical set and can be compared by their mean scores
#' directly, without the pairwise construction of the scaled relative skill.
#'
#' @param scores Scoringutils scores object with columns model, location,
#'   nowcast_date, target_date and `score_type`.
#' @param models Character vector of the models in the common set.
#' @param score_type Character string indicating which score metric to use.
#'   Rows where it is missing are dropped before finding the common set.
#' @importFrom dplyr filter group_by ungroup n_distinct
#' @importFrom rlang sym
#' @returns `scores` restricted to the rows of `models` for units scored by
#'   all of them.
#' @autoglobal
get_common_set_scores <- function(scores,
                                  models,
                                  score_type = c(
                                    "brier_score",
                                    "energy_score"
                                  )) {
  score_type <- rlang::arg_match(score_type)
  missing_models <- setdiff(models, unique(scores$model))
  if (length(missing_models) > 0) {
    cli::cli_abort(
      "Model{?s} not found in {.arg scores}: {.val {missing_models}}."
    )
  }
  as.data.frame(scores) |>
    filter(model %in% models, !is.na(!!sym(score_type))) |>
    group_by(location, nowcast_date, target_date) |>
    filter(n_distinct(model) == length(models)) |>
    ungroup()
}

#' Mean score by model and its ratio to the baseline's mean score
#'
#' On a common set of forecast units, the ratio of mean scores ranks models
#' the same way as their mean scores and is on the same scale as the
#' scaled relative skill (values below 1 favour the model over the
#' baseline).
#'
#' @param scores Scores restricted to a common set by
#'   [get_common_set_scores()], or a resample of them from
#'   [get_resampled_scores()].
#' @inheritParams get_common_set_scores
#' @param baseline Character string naming the baseline model.
#' @importFrom dplyr mutate filter select
#' @returns Data frame with columns `model`, `mean_score` and `estimate`
#'   (the ratio of the model's mean score to the baseline's), one row per
#'   model including the baseline. `estimate`
#'   is `NA` if the baseline has no scores.
#' @autoglobal
get_mean_score_ratio <- function(scores,
                                 score_type = c(
                                   "brier_score",
                                   "energy_score"
                                 ),
                                 baseline = "Hub-baseline") {
  means <- get_mean_score_by_model(scores, score_type)
  baseline_mean <- means$estimate[means$model == baseline]
  if (length(baseline_mean) == 0) baseline_mean <- NA_real_
  means |>
    mutate(
      mean_score = estimate,
      estimate = mean_score / baseline_mean
    ) |>
    select(model, mean_score, estimate)
}

#' Common-set comparison of models with bootstrap confidence intervals
#'
#' Restricts `scores` to the forecast units scored by every model in
#' `models` ([get_common_set_scores()]), computes each model's mean score
#' and its ratio to the baseline's mean score ([get_mean_score_ratio()]),
#' and adds Bonferroni simultaneous confidence intervals for the ratio from
#' the same moving block bootstrap of nowcast dates used for the main
#' analysis ([get_bonferroni_ci()], on the log scale). The baseline row has
#' a ratio of 1 by construction and gets no interval.
#'
#' @inheritParams get_common_set_scores
#' @inheritParams get_mean_score_ratio
#' @inheritParams get_resampled_scores
#' @param alpha Significance level of the simultaneous intervals.
#' @param region Character string labelling the region.
#' @importFrom dplyr filter mutate bind_rows select left_join n_distinct
#' @returns Data frame with one row per model and columns `region`,
#'   `score_type`, `models_in_set`, `n_units`, `n_nowcast_dates`,
#'   `n_target_dates`, `n_locations`, `model`, `mean_score`, `ratio`,
#'   `ci_lower`, `ci_upper`, `n_comparisons`, `crit_value`, `alpha` and
#'   `n_boot`.
#' @autoglobal
get_common_set_comparison <- function(scores,
                                      models,
                                      score_type = c(
                                        "brier_score",
                                        "energy_score"
                                      ),
                                      boot_dates,
                                      alpha,
                                      region,
                                      baseline = "Hub-baseline") {
  score_type <- rlang::arg_match(score_type)
  common <- get_common_set_scores(scores, models, score_type)
  estimates <- get_mean_score_ratio(common, score_type, baseline)

  boot_estimates <- lapply(unique(boot_dates$boot_id), function(b) {
    get_resampled_scores(common, boot_dates, b) |>
      get_mean_score_ratio(score_type, baseline) |>
      mutate(boot_id = b)
  }) |>
    bind_rows() |>
    select(boot_id, model, estimate)

  ci <- get_bonferroni_ci(
    estimates = filter(estimates, model != baseline),
    boot_estimates = boot_estimates,
    alpha = alpha,
    log_scale = TRUE
  ) |>
    select(model, lower, upper, n_comparisons, crit_value, alpha, n_boot)

  common_units <- dplyr::distinct(common, location, nowcast_date, target_date)
  estimates |>
    left_join(ci, by = "model") |>
    mutate(
      region = region,
      score_type = score_type,
      models_in_set = toString(models),
      n_units = nrow(common_units),
      n_nowcast_dates = n_distinct(common_units$nowcast_date),
      n_target_dates = n_distinct(common_units$target_date),
      n_locations = n_distinct(common_units$location)
    ) |>
    select(
      region, score_type, models_in_set, n_units, n_nowcast_dates,
      n_target_dates, n_locations, model, mean_score,
      ratio = estimate, ci_lower = lower, ci_upper = upper,
      n_comparisons, crit_value, alpha, n_boot
    )
}
