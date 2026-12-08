#' Shade the nowcast dates with a retrospective Hub-baseline
#'
#' Hub-baseline nowcasts for nowcast dates before `realtime_start` were
#' created retrospectively, using only the data available as of each nowcast
#' date; from `realtime_start` onwards they were submitted in real time
#' (#142). Adds a light grey band over the retrospective nowcast dates,
#' behind the plot's existing layers, ending halfway between the last
#' retrospective and the first real-time nowcast date. Optionally labels the
#' two periods at the top of the panel.
#'
#' @param p ggplot object with nowcast dates on the x-axis.
#' @param realtime_start Date, the first nowcast date with a real-time
#'   Hub-baseline submission.
#' @param label Boolean indicating whether to label the two periods.
#' @param label_size Numeric, text size of the labels.
#' @importFrom ggplot2 annotate
#' @returns ggplot object
#' @autoglobal
add_baseline_period_shading <- function(p,
                                        realtime_start,
                                        label = FALSE,
                                        label_size = 3) {
  realtime_start <- as.Date(realtime_start)
  # Nowcast dates are weekly, so the band ends half a week before the first
  # real-time nowcast date
  band_end <- realtime_start - 3.5
  # On a log y-axis a lower edge of -Inf becomes NaN and the band is
  # dropped; 0 maps to -Inf there instead
  y_scale <- p$scales$get_scales("y")
  log_y <- !is.null(y_scale) && grepl("log", y_scale$trans$name, fixed = TRUE)
  band <- annotate(
    "rect",
    xmin = -Inf, xmax = band_end, ymin = if (log_y) 0 else -Inf, ymax = Inf,
    fill = "gray85", alpha = 0.6
  )
  p$layers <- c(list(band), p$layers)
  if (isTRUE(label)) {
    p <- p +
      annotate(
        "text",
        x = band_end, y = Inf, label = "Retrospective\nbaseline ",
        hjust = 1, vjust = 1.2, size = label_size, color = "gray30",
        lineheight = 0.9
      ) +
      annotate(
        "text",
        x = band_end, y = Inf, label = " Real-time\n baseline",
        hjust = 0, vjust = 1.2, size = label_size, color = "gray30",
        lineheight = 0.9
      )
  }
  p
}
