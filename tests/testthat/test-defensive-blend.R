# Monthly decisions on the first observation, fills one supplied close later.
defensive_monthly_example <- function(change_future = FALSE) {
  dates <- as.Date(c("2025-01-30", "2025-01-31", "2025-02-03", "2025-02-04",
                     "2025-02-05", "2025-02-06", "2025-03-03", "2025-03-04"))
  prices <- data.frame(Date = dates, A = 10, B = 10)
  volatility <- c(12, 10, 22, 8, 7, 9, 10, 11)
  if (change_future) {
    # Change only dates after the February fill, enough to move a full-sample median.
    prices$A[5:8] <- c(11, 12, 13, 14)
    volatility[5:8] <- c(80, 90, 100, 110)
  }
  regime <- create_regime_buckets(volatility, 50, use_percentiles = TRUE)
  hold_a <- data.frame(Date = dates, A = TRUE, B = FALSE)
  hold_b <- data.frame(Date = dates, A = FALSE, B = TRUE)
  a <- weight_equally(apply_regime(hold_a, regime == "low", partial_weight = 0.30))
  b <- weight_equally(apply_regime(hold_b, regime == "low", partial_weight = 0.30))
  target <- combine_weights(list(a, b), weights = c(0.6, 0.4))
  portfolio <- run_backtest(prices, target, initial_capital = 10000,
                            rebalance = "monthly", trade_delay = 1)
  list(regime = regime, target = target, portfolio = portfolio)
}

test_that("a defensive blend becomes shares and cash only on the scheduled fill", {
  x <- defensive_monthly_example()
  p <- x$portfolio
  expect_equal(as.character(x$regime[1:4]), c("low", "low", "high", "low"))
  expect_equal(x$target$A[3:4], c(0.18, 0.60))
  expect_equal(x$target$B[3:4], c(0.12, 0.40))
  # On 4 February the signal has recovered, but the prior close sets the fill.
  expect_equal(p$positions$A, c(0, 600, 600, 180, 180, 180, 180, 600))
  expect_equal(p$positions$B, c(0, 400, 400, 120, 120, 120, 120, 400))
  expect_equal(p$cash, c(10000, 0, 0, 7000, 7000, 7000, 7000, 0))
  expect_equal(p$portfolio_values, rep(10000, 8))
  expect_equal(unique(p$transactions$DecisionDate), x$target$Date[c(1, 3, 7)])
  expect_equal(unique(p$transactions$Date), x$target$Date[c(2, 4, 8)])
})

test_that("later prices and volatility cannot change an earlier defensive trade", {
  base <- defensive_monthly_example()
  changed <- defensive_monthly_example(change_future = TRUE)
  early <- 1:4
  expect_equal(base$regime[early], changed$regime[early])
  expect_equal(base$target[early, ], changed$target[early, ])
  for (field in c("A", "B")) {
    expect_equal(base$portfolio$positions[[field]][early],
                 changed$portfolio$positions[[field]][early])
  }
  expect_equal(base$portfolio$cash[early], changed$portfolio$cash[early])
  expect_equal(base$portfolio$portfolio_values[early], changed$portfolio$portfolio_values[early])
  expect_false(identical(base$regime[7], changed$regime[7]))
  expect_false(identical(base$portfolio$portfolio_values[5], changed$portfolio$portfolio_values[5]))
})
