test_that("positive costs produce lower net results through both forwarders", {
  data(sample_prices_weekly)
  features <- list(momentum = panel_lag(calc_momentum(sample_prices_weekly, 12L), 1L))
  labels <- make_labels(sample_prices_weekly, horizon = 4L)
  model <- ml_make_model("linear")
  schedule <- list(is = 104L, oos = 4L, step = 4L)
  grid <- list(top_k = 5L, temperature = 12, method = "rank", transform = "none")
  args <- list(features_list = features, labels = labels, prices = sample_prices_weekly,
               fit_fn = model$fit, predict_fn = model$predict, schedule = schedule,
               grid = grid, caps = list(max_per_symbol = 1))
  g <- do.call(tune_ml_backtest, c(args, list(cost_bps = 0)))
  n <- do.call(tune_ml_backtest, c(args, list(cost_bps = 10)))
  expect_equal(nrow(n), 1L)
  expect_lt(n$ann_return, g$ann_return)
  g <- do.call(wf_sweep_tabular, c(args, list(cost_bps = 0, max_windows = 2L)))
  n <- do.call(wf_sweep_tabular, c(args, list(cost_bps = 10, max_windows = 2L)))
  expect_lt(n$annret_mean, g$annret_mean)
})
