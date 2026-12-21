library(testthat)
library(recipes)

test_that("cross-boundary distances work for day, week, and month periods", {
  # Daily: 23:55 vs 00:05 = 10 mins (1/6 hour)
  expect_equal(angular_hour_diff(23 + 55/60, 5/60), 10/60, tolerance = 1e-6)
  # Weekly: Saturday night (6.9) vs Sunday morning (0.1) = 0.2 days apart
  expect_equal(angular_cycle_diff(6.9, 0.1, period = 7), 0.2, tolerance = 1e-6)
  expect_equal(circular_chord_dist(0, 3.5, period = 7), 2, tolerance = 1e-6)
})

test_that("profile_user_clock supports day, week, and month cycles", {
  data("fraud_transactions", package = "circfraud")
  prof_day <- profile_user_clock(fraud_transactions, user_id, timestamp, cycle = "day")
  prof_wk  <- profile_user_clock(fraud_transactions, user_id, timestamp, cycle = "week")
  prof_mo  <- profile_user_clock(fraud_transactions, user_id, timestamp, cycle = "month")

  night <- prof_day[prof_day$user_id == "user_night_shift", ]
  expect_true(night$mean_pos > 23.5 || night$mean_pos < 0.5)
  expect_gt(night$concentration_rho, 0.95)
  expect_equal(prof_wk$cycle[1], "week")
  expect_equal(prof_mo$cycle[1], "month")
})

test_that("step_cyclical_time engineers multi-scale features cleanly", {
  data("fraud_transactions", package = "circfraud")
  baked <- recipe(is_fraud ~ timestamp + amount, data = fraud_transactions) |>
    step_cyclical_time(timestamp, cycles = c("day", "week", "month")) |>
    prep() |>
    bake(new_data = NULL)

  expected_cols <- c(
    "timestamp_day_cos", "timestamp_day_sin",
    "timestamp_week_cos", "timestamp_week_sin",
    "timestamp_month_cos", "timestamp_month_sin"
  )
  expect_true(all(expected_cols %in% names(baked)))
  expect_equal(baked$timestamp_week_cos^2 + baked$timestamp_week_sin^2, rep(1, nrow(baked)), tolerance = 1e-6)
  expect_equal(baked$timestamp_month_cos^2 + baked$timestamp_month_sin^2, rep(1, nrow(baked)), tolerance = 1e-6)
})
