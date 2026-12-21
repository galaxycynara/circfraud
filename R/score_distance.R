#' Shortest Angular Distance Across Any Cycle Boundary
#'
#' @param pos_a Numeric vector of positions in cycle units (e.g., 0-24h or 0-7d).
#' @param pos_b Numeric vector of positions in cycle units.
#' @param period Total length of one full cycle (default `24` for hours; use `7` for days).
#' @return Shortest circular distance in cycle units (`0` to `period / 2`).
#' @export
angular_cycle_diff <- function(pos_a, pos_b, period = 24) {
  diff <- abs(pos_a - pos_b) %% period
  ifelse(diff > (period / 2), period - diff, diff)
}

#' Backward-Compatible Alias for 24-Hour Angular Distance
#' @inheritParams angular_cycle_diff
#' @export
angular_hour_diff <- function(pos_a, pos_b) {
  angular_cycle_diff(pos_a, pos_b, period = 24)
}

#' Euclidean Chord Distance on the Unit Circle
#'
#' @param pos_a Numeric vector of positions in cycle units.
#' @param pos_b Numeric vector of positions in cycle units.
#' @param period Total length of one full cycle (default `24`).
#' @return Euclidean chord distance (`0` to `2`).
#' @export
circular_chord_dist <- function(pos_a, pos_b, period = 24) {
  rad_a <- 2 * pi * (pos_a / period)
  rad_b <- 2 * pi * (pos_b / period)
  sqrt((cos(rad_a) - cos(rad_b))^2 + (sin(rad_a) - sin(rad_b))^2)
}
