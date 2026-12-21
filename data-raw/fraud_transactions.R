library(tibble)
library(lubridate)
set.seed(42)
u1 <- ymd_hms("2026-12-01 00:00:00") + days(0:19) + minutes(round(rnorm(20, 0, 20)))
u2 <- c(ymd_hms("2026-12-01 13:30:00") + days(0:18) + minutes(round(rnorm(19, 0, 35))), ymd_hms("2026-12-20 03:15:00"))
u3 <- ymd_hms("2026-12-01 00:00:00") + days(0:19) + minutes(sample(0:1439, 20, replace = TRUE))
fraud_transactions <- tibble(
  tx_id = sprintf("TX%03d", 1:60),
  user_id = rep(c("user_night_shift", "user_day_routine", "user_bot_erratic"), each = 20),
  timestamp = c(u1, u2, u3),
  amount = round(c(rlnorm(20, 3.2, 0.4), c(rlnorm(19, 3.5, 0.3), 1450.00), rlnorm(20, 4.0, 0.8)), 2),
  is_fraud = c(rep(FALSE, 39), TRUE, rep(TRUE, 20))
)
usethis::use_data(fraud_transactions, overwrite = TRUE)
