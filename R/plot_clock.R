#' Plot Projected Transactions on a Unit Circle (Day, Week, or Month)
#'
#' @param data A data frame containing a POSIXct timestamp column.
#' @param time_col Unquoted POSIXct timestamp column.
#' @param cycle Cycle scale: `"day"`, `"week"`, or `"month"`.
#' @param label_format Optional `strftime` format (defaults automatically by cycle).
#' @return A `ggplot` object.
#' @export
#' @importFrom ggplot2 ggplot aes annotate geom_point geom_text coord_fixed xlim ylim labs theme_minimal
plot_cyclical_clock <- function(data, time_col, cycle = c("day", "week", "month"), label_format = NULL) {
  cycle <- match.arg(cycle)
  if (is.null(label_format)) {
    label_format <- switch(cycle, day = "%H:%M", week = "%a %H:%M", month = "%b %d")
  }
  proj_data <- project_cyclical_time(data, {{ time_col }}, cycle = cycle)
  circle_ref <- data.frame(x = cos(seq(0, 2 * pi, length.out = 200)), y = sin(seq(0, 2 * pi, length.out = 200)))

  ggplot2::ggplot(proj_data, ggplot2::aes(x = time_cos, y = time_sin)) +
    ggplot2::annotate("path", x = circle_ref$x, y = circle_ref$y, color = "grey80", linetype = "dashed") +
    ggplot2::geom_point(size = 3, color = "firebrick") +
    ggplot2::geom_text(ggplot2::aes(label = format({{ time_col }}, label_format)), vjust = -1, size = 3.5) +
    ggplot2::coord_fixed() + ggplot2::xlim(-1.3, 1.3) + ggplot2::ylim(-1.3, 1.3) +
    ggplot2::labs(
      title = paste("Cyclical Projection:", tools::toTitleCase(cycle), "Cycle"),
      x = "cos(2pi * t / T)",
      y = "sin(2pi * t / T)"
    ) +
    ggplot2::theme_minimal()
}
