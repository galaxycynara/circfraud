#' Multi-Scale Cyclical Time Projection Step for Recipes
#'
#' @param recipe A recipe object.
#' @param ... Selector functions for POSIXct variables.
#' @param cycles Character vector of cycles to engineer: any combination of `"day"`, `"week"`, `"month"`.
#' @param role Analysis role for created terms.
#' @param trained Logical indicating if step is trained.
#' @param columns Character vector of variable names.
#' @param keep_original_cols Keep original timestamp columns.
#' @param skip Skip step when baking.
#' @param id Unique step identifier.
#' @return Updated recipe object.
#' @export
#' @importFrom recipes add_step step rand_id recipes_eval_select prep bake
step_cyclical_time <- function(recipe, ..., cycles = c("day", "week", "month"), role = "predictor",
                               trained = FALSE, columns = NULL, keep_original_cols = FALSE,
                               skip = FALSE, id = recipes::rand_id("cyclical_time")) {
  cycles <- match.arg(cycles, choices = c("day", "week", "month"), several.ok = TRUE)
  recipes::add_step(recipe, step_cyclical_time_new(rlang::enquos(...), cycles, role, trained, columns, keep_original_cols, skip, id))
}

step_cyclical_time_new <- function(terms, cycles, role, trained, columns, keep_original_cols, skip, id) {
  recipes::step(subclass = "cyclical_time", terms = terms, cycles = cycles, role = role, trained = trained,
                columns = columns, keep_original_cols = keep_original_cols, skip = skip, id = id)
}

#' @export
prep.step_cyclical_time <- function(x, training, info = NULL, ...) {
  col_names <- recipes::recipes_eval_select(x$terms, training, info)
  step_cyclical_time_new(x$terms, x$cycles, x$role, TRUE, col_names, x$keep_original_cols, x$skip, x$id)
}

#' @export
bake.step_cyclical_time <- function(object, new_data, ...) {
  for (col_name in object$columns) {
    ts_vec <- new_data[[col_name]]
    h_frac <- lubridate::hour(ts_vec) + lubridate::minute(ts_vec) / 60 + lubridate::second(ts_vec) / 3600

    for (cyc in object$cycles) {
      if (cyc == "day") {
        rad <- 2 * pi * (h_frac / 24)
      } else if (cyc == "week") {
        rad <- 2 * pi * (((lubridate::wday(ts_vec) - 1) + h_frac / 24) / 7)
      } else if (cyc == "month") {
        rad <- 2 * pi * (((lubridate::mday(ts_vec) - 1) + h_frac / 24) / as.numeric(lubridate::days_in_month(ts_vec)))
      }
      new_data[[paste0(col_name, "_", cyc, "_cos")]] <- cos(rad)
      new_data[[paste0(col_name, "_", cyc, "_sin")]] <- sin(rad)
    }
  }
  if (!object$keep_original_cols) new_data <- new_data[, !(names(new_data) %in% object$columns), drop = FALSE]
  tibble::as_tibble(new_data)
}
