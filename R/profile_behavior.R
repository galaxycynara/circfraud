#' Profile User Temporal Consistency Across Day, Week, or Month
#'
#' @param data A data frame containing user IDs and timestamps.
#' @param user_col Unquoted user identifier column.
#' @param time_col Unquoted POSIXct timestamp column.
#' @param cycle Cycle scale: `"day"` (default), `"week"`, or `"month"`.
#' @return Summarized tibble with `mean_pos`, `concentration_rho`, and `circ_variance`.
#' @export
#' @importFrom dplyr group_by summarise mutate n
#' @importFrom circular circular mean.circular rho.circular
profile_user_clock <- function(data, user_col, time_col, cycle = c("day", "week", "month")) {
  cycle <- match.arg(cycle)
  period_ref <- switch(cycle, day = 24, week = 7, month = 30.4375)

  data |>
    project_cyclical_time({{ time_col }}, cycle = cycle) |>
    dplyr::mutate(circ_obj = circular::circular(angle_rad, units = "radians", modulo = "2pi")) |>
    dplyr::group_by({{ user_col }}) |>
    dplyr::summarise(
      cycle = cycle,
      tx_count = dplyr::n(),
      mean_rad = circular::mean.circular(circ_obj),
      mean_pos = (as.numeric(mean_rad) * period_ref / (2 * pi)) %% period_ref,
      concentration_rho = as.numeric(circular::rho.circular(circ_obj)),
      circ_variance = 1 - concentration_rho,
      .groups = "drop"
    )
}
