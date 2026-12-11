# Hub-baseline submissions for nowcast dates before this date were created
# retrospectively, using only the data snapshots that would have been
# available as of each nowcast date; from this date onwards they were
# submitted in real time (#142).
realtime_baseline_start <- as.Date("2025-04-02")

baseline_period_levels <- c(
  "Retrospective Hub-baseline", "All nowcast dates", "Real-time Hub-baseline"
)

#' Shade the nowcast dates with a retrospective Hub-baseline
#'
#' Adds a light grey band over the nowcast dates before `realtime_start`
#' (when Hub-baseline nowcasts were created retrospectively), behind the
#' plot's existing layers, ending halfway between the last retrospective and
#' the first real-time nowcast date (#142). The band is mapped to `fill` so
#' it can have a legend entry.
#'
#' @param p ggplot object with nowcast dates on the x-axis.
#' @param realtime_start Date, the first nowcast date with a real-time
#'   Hub-baseline submission.
#' @param show_legend Boolean indicating whether to show a legend entry for
#'   the band.
#' @importFrom ggplot2 geom_rect scale_fill_manual guide_legend
#' @returns ggplot object
#' @autoglobal
add_baseline_period_shading <- function(p,
                                        realtime_start =
                                          realtime_baseline_start,
                                        show_legend = FALSE) {
  realtime_start <- as.Date(realtime_start)
  label <- "Hub-baseline created retrospectively"
  # On a log y-axis a lower edge of -Inf becomes NaN and the band is
  # dropped; 0 maps to -Inf there instead
  y_scale <- p$scales$get_scales("y")
  log_y <- !is.null(y_scale) && grepl("log", y_scale$trans$name, fixed = TRUE)
  band_df <- data.frame(
    # Nowcast dates are weekly, so the band ends half a week before the
    # first real-time nowcast date
    xmin = -Inf, xmax = realtime_start - 3.5,
    ymin = if (log_y) 0 else -Inf, ymax = Inf,
    period = label
  )
  band <- geom_rect(
    data = band_df,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = period),
    alpha = 0.6, inherit.aes = FALSE
  )
  p$layers <- c(list(band), p$layers)
  p <- suppressMessages(
    p + scale_fill_manual(
      name = NULL,
      values = stats::setNames("gray85", label)
    )
  )
  p + guides(fill = if (isTRUE(show_legend)) guide_legend() else "none")
}

#' Scaled relative skill overall and within each baseline period
#'
#' Runs the pairwise tournament against the Hub-baseline used in the main
#' figures on all nowcast dates ("Overall") and separately on the nowcast
#' dates with a retrospective and a real-time Hub-baseline (#142), so each
#' period's SRSS compares models only on that period's nowcast dates.
#'
#' @param scores_obj Scoringutils scores object.
#' @param score_type Character string indicating which score metric to use.
#' @param by Character vector of additional columns to compare within, e.g.
#'   "horizon" or "location". `NULL` for the overall comparison.
#' @param realtime_start Date, the first nowcast date with a real-time
#'   Hub-baseline submission.
#' @returns Data frame with columns `model`, the `by` columns,
#'   `baseline_period` (factor: retrospective, overall, real-time) and
#'   `srss`.
#' @autoglobal
get_srss_by_baseline_period <- function(scores_obj,
                                        score_type = c(
                                          "brier_score", "energy_score"
                                        ),
                                        by = NULL,
                                        realtime_start =
                                          realtime_baseline_start) {
  score_type <- rlang::arg_match(score_type)
  scored <- scores_obj |>
    dplyr::ungroup() |>
    filter(!is.na(!!sym(score_type))) |>
    mutate(
      horizon = as.integer(target_date - nowcast_date),
      baseline_period = ifelse(
        nowcast_date < as.Date(realtime_start),
        "Retrospective Hub-baseline", "Real-time Hub-baseline"
      )
    )
  pairwise <- function(x, by_cols) {
    out <- scoringutils::get_pairwise_comparisons(
      x,
      baseline = "Hub-baseline",
      metric = score_type,
      by = by_cols
    ) |>
      filter(model != "Hub-baseline", compare_against == "Hub-baseline") |>
      as.data.frame()
    out$srss <- out[[glue::glue("{score_type}_scaled_relative_skill")]]
    out[, c("model", by_cols, "srss")]
  }
  overall <- pairwise(scored, by)
  overall$baseline_period <- "All nowcast dates"
  periods <- pairwise(scored, c(by, "baseline_period"))
  out <- dplyr::bind_rows(overall, periods)
  out$baseline_period <- factor(
    out$baseline_period,
    levels = baseline_period_levels
  )
  out
}

#' Fixed x positions for baseline-period points
#'
#' Places each period at a fixed offset from its category (retrospective
#' left, all dates centre, real-time right), so positions stay the same
#' when a period is absent. `position_dodge()` instead spreads whichever
#' periods are present, which would move the all-dates point off centre for
#' a model with no retrospective submissions (CADPH-CATaMaran).
#'
#' @param category Factor or character vector of x categories.
#' @param period Factor of baseline periods with levels
#'   `baseline_period_levels`.
#' @param width Numeric, total width spanned by the three periods.
#' @returns Numeric vector of x positions.
get_period_x <- function(category, period, width) {
  category <- as.factor(category)
  n_periods <- length(baseline_period_levels)
  period_offset <- (as.integer(period) - 2) * width / n_periods
  as.integer(category) + period_offset
}

#' Discrete-looking x scale for points placed with `get_period_x()`
#'
#' @param category Factor or character vector of x categories.
#' @param ... Passed to `scale_x_continuous()`.
#' @importFrom ggplot2 scale_x_continuous
#' @returns ggplot2 scale
get_period_x_scale <- function(category, ...) {
  lvls <- levels(as.factor(category))
  scale_x_continuous(
    breaks = seq_along(lvls), labels = lvls,
    limits = c(0.5, length(lvls) + 0.5), expand = c(0, 0), ...
  )
}

#' Shared scales for the baseline-period figures
#'
#' Model keeps its colour and shape; the baseline period is shown by
#' transparency (and, where points are dodged, by position: retrospective
#' left, overall centre, real-time right).
#'
#' @param ylim Numeric vector of length 2, y-axis limits (log scale).
#' @param label Character string, the score label for the y-axis.
#' @param show_model_legend Boolean indicating whether to show the model
#'   legend. Show it on one panel containing every model, so the collected
#'   figure has a single model legend.
#' @importFrom ggplot2 scale_alpha_manual
#' @returns List of ggplot components.
#' @autoglobal
baseline_period_scales <- function(ylim, label, show_model_legend = FALSE) {
  plot_components_list <- plot_components()
  # Every panel lists every model (and the same periods), so patchwork can
  # collect them into one legend
  models <- setdiff(names(plot_components_list$model_colors), "Hub-baseline")
  list(
    geom_hline(yintercept = 1, linetype = "dashed", color = "gray50"),
    scale_color_manual(
      name = "Model",
      values = plot_components_list$model_colors,
      limits = models
    ),
    scale_shape_manual(
      name = "Model",
      values = plot_components_list$model_shapes,
      limits = models
    ),
    scale_alpha_manual(
      name = "Nowcast dates",
      values = stats::setNames(c(0.3, 1, 0.6), baseline_period_levels),
      labels = stats::setNames(
        paste(baseline_period_levels, c("(left)", "(centre)", "(right)")),
        baseline_period_levels
      ),
      drop = FALSE
    ),
    scale_y_continuous(trans = "log10", breaks = get_log_breaks(ylim)),
    coord_cartesian(ylim = ylim),
    labs(x = "", y = glue::glue("Scaled relative skill\n({label})")),
    guides(
      color = if (show_model_legend) {
        guide_legend(title.position = "top", nrow = 1)
      } else {
        "none"
      },
      shape = if (show_model_legend) {
        guide_legend(title.position = "top", nrow = 1)
      } else {
        "none"
      },
      alpha = guide_legend(
        title.position = "top", nrow = 1,
        override.aes = list(shape = 16, size = 4)
      )
    )
  )
}

#' Overall SRSS by baseline period (version of the Fig. 6 SRSS panels)
#'
#' @param scores_obj Scoringutils scores object.
#' @param score_type Character string indicating which score metric to use.
#' @param title Character string indicating title, default is NULL.
#' @param realtime_start Date, the first nowcast date with a real-time
#'   Hub-baseline submission.
#' @param show_model_legend Boolean indicating whether to show the model
#'   legend.
#' @returns ggplot object
#' @autoglobal
get_plot_overall_by_period <- function(scores_obj,
                                       score_type = c(
                                         "brier_score", "energy_score"
                                       ),
                                       title = NULL,
                                       realtime_start =
                                         realtime_baseline_start,
                                       show_model_legend = FALSE) {
  score_type <- rlang::arg_match(score_type)
  label <- if (score_type == "brier_score") "Brier score" else "Energy score"
  srss <- get_srss_by_baseline_period(
    scores_obj, score_type,
    realtime_start = realtime_start
  )
  ylim <- get_symmetric_log_limits(srss$srss, min_limit = 1.1)
  srss$x <- get_period_x(srss$model, srss$baseline_period, width = 0.7)
  p <- ggplot(srss, aes(
    x = x, y = srss, color = model, shape = model,
    alpha = baseline_period
  )) +
    geom_point(size = 4) +
    baseline_period_scales(ylim, label, show_model_legend) +
    get_period_x_scale(srss$model, name = "model") +
    get_plot_theme() +
    theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
  if (!is.null(title)) {
    p <- p + ggtitle(title)
  }
  p
}

#' SRSS by horizon and baseline period (version of the Fig. 6 horizon
#' panels)
#'
#' One column per baseline period.
#'
#' @inheritParams get_plot_overall_by_period
#' @importFrom ggplot2 facet_wrap geom_line geom_vline
#' @returns ggplot object
#' @autoglobal
get_plot_horizon_by_period <- function(scores_obj,
                                       score_type = c(
                                         "brier_score", "energy_score"
                                       ),
                                       title = NULL,
                                       realtime_start =
                                         realtime_baseline_start) {
  score_type <- rlang::arg_match(score_type)
  label <- if (score_type == "brier_score") "Brier score" else "Energy score"
  srss <- get_srss_by_baseline_period(
    scores_obj, score_type,
    by = "horizon", realtime_start = realtime_start
  )
  ylim <- get_symmetric_log_limits(srss$srss, min_limit = 1.1)
  p <- ggplot(srss, aes(x = horizon, y = srss, color = model)) +
    geom_line(linewidth = 1) +
    geom_point(aes(shape = model)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
    facet_wrap(~baseline_period, nrow = 1) +
    baseline_period_scales(ylim, label) +
    # The model legend comes from the point panels
    guides(alpha = "none", color = "none", shape = "none") +
    labs(x = "Horizon (days)") +
    get_plot_theme()
  if (!is.null(title)) {
    p <- p + ggtitle(title)
  }
  p
}

#' SRSS by location and baseline period (version of the Fig. 7 SRSS
#' panels)
#'
#' @inheritParams get_plot_overall_by_period
#' @param seq_counts_by_loc Total sequences for each location, used to
#'   order the locations as in Fig. 7.
#' @returns ggplot object
#' @autoglobal
get_plot_by_location_by_period <- function(scores_obj,
                                           seq_counts_by_loc,
                                           score_type = c(
                                             "brier_score", "energy_score"
                                           ),
                                           realtime_start =
                                             realtime_baseline_start,
                                           show_model_legend = FALSE) {
  score_type <- rlang::arg_match(score_type)
  label <- if (score_type == "brier_score") "Brier score" else "Energy score"
  srss <- get_srss_by_baseline_period(
    scores_obj, score_type,
    by = "location", realtime_start = realtime_start
  ) |>
    left_join(seq_counts_by_loc, by = "location") |>
    arrange(desc(total_seq), location) |>
    mutate(location = factor(location, levels = unique(location)))
  ylim <- get_symmetric_log_limits(srss$srss, min_limit = 1.1)
  srss$x <- get_period_x(srss$location, srss$baseline_period, width = 0.75)
  ggplot(srss, aes(
    x = x, y = srss, color = model, shape = model,
    alpha = baseline_period
  )) +
    geom_point(size = 2.5) +
    baseline_period_scales(ylim, label, show_model_legend) +
    get_period_x_scale(srss$location, name = "location") +
    get_plot_theme()
}

#' Combine and save a baseline-period figure
#'
#' @param plots List of ggplot objects, in the order of the letters in
#'   `design`.
#' @param design Character string, a patchwork layout design.
#' @param plot_name Name of the plot.
#' @param width,height Numeric, figure size in inches.
#' @param output_fp Directory to save the figure.
#' @importFrom patchwork wrap_plots plot_annotation plot_layout
#' @returns patchwork object
#' @autoglobal
save_baseline_period_figure <- function(plots, design, plot_name,
                                        width = 14, height = 12,
                                        output_fp = file.path(
                                          "output", "figs",
                                          "overall_scores", "supp"
                                        )) {
  combined_fig <- wrap_plots(plots) +
    plot_layout(design = design, guides = "collect") +
    plot_annotation(
      tag_levels = "A",
      tag_suffix = "",
      theme = theme(
        legend.position = "top",
        legend.box = "vertical",
        legend.title = element_text(hjust = 0.5),
        plot.tag = element_text(size = 14, face = "bold")
      )
    )
  dir_create(output_fp, recurse = TRUE)
  ggsave(
    file.path(output_fp, glue::glue("{plot_name}.png")),
    plot = combined_fig,
    width = width,
    height = height,
    dpi = 300
  )
  combined_fig
}
