test_that("lagged signals use the matching dates on both price calendars", {
  d <- as.Date("2024-01-01") + 0:41
  daily <- data.frame(Date = d[as.POSIXlt(d)$wday %in% 1:5],
                      A = 100 + (1:30) / 10, B = rep(c(100, 105), 15))
  weekly <- daily[seq(5, 30, 5), ]
  signal <- function(x) ml_prepare_features(weekly, x, "vol3d_walign")[[1]]
  before <- signal(daily)
  changed <- daily
  changed$A[29] <- 220
  returns <- daily$A[18:20] / daily$A[17:19] - 1
  expect_equal(before$A[5], sqrt(mean((returns - mean(returns))^2)), tolerance = 1e-8)
  expect_equal(signal(changed)$A[5], before$A[5])
  for (x in list(daily, changed)) {
    shuffled <- x[c(1:19, 29, 20:28, 30), ]
    expect_error(signal(shuffled), "unique, increasing")
    expect_error(calc_rolling_volatility(shuffled, 3), "unique, increasing")
  }
  weeks <- data.frame(Date = as.Date("2024-01-05") + 7 * (0:15), A = 101:116)
  expect_true(is.na(ml_prepare_features(weeks, include = "mom12")$mom12$A[13]))
  bad <- weeks[c(1:12, 16, 13:15), ]
  expect_error(ml_prepare_features(bad, include = "mom12"), "Weekly prices")
  expect_error(ml_prepare_features(bad, include = "rsi14"), "Weekly prices")
  expect_error(panel_lag(bad), "unique, increasing")
  expect_error(calc_momentum(bad), "unique, increasing")
  weeks$Date[2] <- weeks$Date[1]
  expect_error(ml_prepare_features(weeks, include = "mom12"), "unique, increasing")
  daily$Date[1] <- NA
  expect_error(signal(daily), "nonmissing")
})

test_that("group names identify fitted models independently of factor codes", {
  d <- as.Date("2024-01-01") + 0:5
  p <- data.frame(Date = d, A = c(100, 110, rep(121, 4)), B = c(100, 90, rep(81, 4)))
  x <- data.frame(Date = d, A = 1, B = 1)
  y <- make_labels(p, 1, "simple")
  fit <- function(X, y) mean(y)
  predict_group <- function(m, X) m
  g <- c("Z", "D")
  for (key in list(g, factor(g, levels = rev(g)), factor(g, levels = g))) {
    mapping <- data.frame(Symbol = c("A", "B"), Group = key, stringsAsFactors = FALSE)
    cfg <- list(fit_fn = fit, predict_fn = predict_group, is_periods = 3,
                oos_periods = 3, step = 3, group = "per_group", group_map = mapping)
    tab <- do.call(roll_fit_predict, c(list(list(x), y), cfg))
    seq_scores <- do.call(roll_fit_predict_seq, c(list(list(x), y, steps = 1,
                                                        min_train_samples = 1), cfg))
    for (scores in list(tab, seq_scores))
      expect_equal(c(scores$A[4], scores$B[4]), c(.1, -.1))
    result <- ml_backtest(list(x), y, fit, predict_group,
                          schedule = list(is = 3, oos = 3, step = 3),
                          group = "per_group", group_map = mapping,
                          selection = list(top_k = 1), caps = list(max_per_symbol = 1),
                          weighting = list(method = "equal"), prices = p)
    expect_equal(c(result$weights$A[4], result$weights$B[4]), c(1, 0))
    expect_identical(mapping$Group, key)
  }
})

# Only the first invested interval earns a return, 10%, 20% and 30% respectively.
three_asset_grid <- function() {
  d <- as.Date("2024-01-01") + 0:5
  p <- data.frame(Date = d, A = c(10,11,10,10,11,11), B = c(10,11,10,10,12,12),
                  C = c(10,9,10,10,13,13))
  list(features_list = list(data.frame(Date = d, A = 3, B = 2, C = 1)),
       labels = make_labels(p, 1), prices = p,
       fit_fn = function(X, y) 1, predict_fn = function(m, X) X[, 1],
       schedule = list(is = 3, oos = 3, step = 3), freq = 3)
}

test_that("a single tuning column keeps its name and changes the portfolio", {
  tune <- function(grid) {
    r <- do.call(tune_ml_backtest, c(three_asset_grid(), list(
      grid = grid, caps = list(max_per_symbol = 1),
      weighting_defaults = list(method = "equal"))))
    r[order(r$top_k)]
  }
  one <- tune(list(top_k = 1:2))
  two <- tune(list(top_k = 1:2, method = "equal"))
  expect_identical(one$top_k, 1:2)
  expect_equal(one$total_return, c(.10, .15))
  expect_equal(one$total_return, two$total_return)
})

test_that("warmup can use the full training window without trading on training dates", {
  p <- data.frame(Date = as.Date("2024-01-01") + 0:12,
                  A = c(10,11,10,12,11,13,15,14,16,17,18,19.8,21.78))
  sizes <- integer()
  build <- function(prices, params, ...) {
    sizes <<- c(sizes, nrow(prices))
    weight_equally(filter_top_n(calc_momentum(prices, params$lag), 1))
  }
  run <- function(n) run_walk_forward(p, list(lag = 2), build,
      is_periods = 10, oos_periods = 3, warmup_periods = n)$oos_stitched
  short <- run(9)
  expect_equal(tail(sizes, 1), 12)
  full <- run(10)
  expect_equal(tail(sizes, 1), 13)
  expect_equal(full, short)
  expect_equal(full$Date, p$Date[11:13])
  expect_equal(full$Value, 5555 * p$A[11:13] + 10)
  expect_error(run(11), "cannot exceed is_periods")
  expect_error(run(-1), "warmup_periods")
  expect_error(run(2.5), "warmup_periods")
})

test_that("ranked sweep results retain stock counts only when requested", {
  g <- data.frame(Symbol = c("A","B","C"), Group = c("X","X","Y"))
  grid <- list(top_k = 3, temperature = 10, method = "equal", transform = "none")
  sweep_grid <- function(cfg) do.call(wf_sweep_tabular, c(three_asset_grid(), list(
    grid = cfg, group_map = g, cost_bps = 50,
    caps = list(max_per_symbol = 1, max_per_group = .30))))
  plain <- sweep_grid(grid)
  expect_false("max_per_group" %in% names(plain))
  grid$max_per_group <- 1:2
  ranked <- sweep_grid(grid)
  expect_identical(ranked$max_per_group, 2:1)
  expect_equal(ranked$annret_mean, c(.1316775, .1167))
  expect_equal(plain$annret_mean, ranked$annret_mean[1])
})
