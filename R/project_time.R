#' Project Timestamps onto a Unit Circle (Day, Week, or Month)
#'
#' @param data A data frame containing a timestamp column.
#' @param time_col Unquoted name of the POSIXct timestamp column.
#' @param cycle Cycle scale: `"day"` (24h), `"week"` (7d), or `"month"` (days in month).
#' @return Data frame with `cycle_pos`, `cycle_period`, `angle_rad`, `time_cos`, and `time_sin`.
#' @export
#' @importFrom dplyr mutate
#' @importFrom lubridate hour minute second wday mday days_in_month
project_cyclical_time <- function(data, time_col, cycle = c("day", "week", "month")) {
  cycle <- match.arg(cycle)
  data |>
    dplyr::mutate(
      .h_frac = lubridate::hour({{ time_col }}) +
                lubridate::minute({{ time_col }}) / 60 +
                lubridate::second({{ time_col }}) / 3600,
      cycle_pos = dplyr::case_when(
        cycle == "day"   ~ .h_frac,
        cycle == "week"  ~ (lubridate::wday({{ time_col }}) - 1) + (.h_frac / 24),
        cycle == "month" ~ (lubridate::mday({{ time_col }}) - 1) + (.h_frac / 24)
      ),
      cycle_period = dplyr::case_when(
        cycle == "day"   ~ 24,
        cycle == "week"  ~ 7,
        cycle == "month" ~ as.numeric(lubridate::days_in_month({{ time_col }}))
      ),
      angle_rad = 2 * pi * (cycle_pos / cycle_period),
      time_cos = cos(angle_rad),
      time_sin = sin(angle_rad)
    ) |>
    dplyr::select(-".h_frac")
}
