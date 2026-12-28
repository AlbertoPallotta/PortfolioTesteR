test_that("a ticker cannot replace the exposure matrix or gross balance", {
  d <- as.Date("2024-01-02") + 0:1
  for (ticker in c("M", "gross_pos")) {
    w <- data.table::data.table(Date = d[1], A = 0.2, B = 0.8)
    data.table::setnames(w, "A", ticker)
    before <- data.table::copy(w)
    capped <- cap_exposure(w, max_per_symbol = 0.1, cash_col = "Cash")
    expect_identical(names(capped), c("Date", ticker, "B", "Cash"))
    expect_identical(capped$Date, d[1])
    expect_equal(as.numeric(as.data.frame(capped)[1, -1]), c(0.1, 0.1, 0.8))
    expect_identical(as.data.frame(w), as.data.frame(before))
  }
  w <- data.frame(Date = d, A = c(.8, 0), gross_pos = c(.2, 0), M = c(0, .9))
  z <- cap_exposure(w, .1, cash_col = "Cash")
  expect_equal(z$A, c(.1, 0))
  expect_equal(z$gross_pos, c(.1, 0))
  expect_equal(z$M, c(0, .1))
  expect_equal(z$Cash, c(.8, .9))
  expect_equal(rowSums(as.data.frame(z)[-1]), c(1, 1))
})

test_that("rank selection and allocation use the loop index even with ticker j", {
  d <- as.Date("2024-01-02") + 0:1
  for (i in 1:3) {
    scores <- data.table::data.table(Date = d, A = c(4, 1), B = c(2, 2), C = c(1, 2))
    data.table::setnames(scores, i + 1L, "j")
    saved <- data.table::copy(scores)
    all_stocks <- data.table::copy(scores)
    for (nm in names(scores)[-1]) data.table::set(all_stocks, j = nm, value = c(1, .3))
    mask <- data.table::copy(all_stocks)
    values <- function(x) {
      expect_identical(names(x), names(saved))
      expect_identical(x$Date, d)
      unname(as.matrix(as.data.frame(x)[-1]))
    }
    expect_equal(values(filter_top_n(scores, 2)), rbind(c(1, 1, 0), c(0, 1, 1)))
    expect_equal(values(filter_top_n(scores, 2, ascending = TRUE)),
                 rbind(c(0, 1, 1), c(1, 1, 0)))
    expect_equal(values(weight_by_rank(all_stocks, scores)),
                 rbind(c(3, 2, 1) / 6, .3 * c(1, 2.5, 2.5) / 6))
    expect_equal(values(weight_by_signal(all_stocks, scores)),
                 rbind(c(4, 2, 1) / 7, .3 * c(1, 2, 2) / 5))
    expect_identical(as.data.frame(scores), as.data.frame(saved))
    expect_identical(as.data.frame(all_stocks), as.data.frame(mask))
  }
})

test_that("risk allocations remain unchanged when a stock is renamed", {
  prices <- data.frame(Date = as.Date("2024-01-01") + 0:6,
                       A = c(10,11,10,11,10,11,12), B = c(20,21,21,21,20,20,21))
  selected <- data.frame(Date = prices$Date[6:7], A = 1, B = 1)
  for (allocate in list(weight_by_risk_parity, weight_by_hrp)) {
    run <- function(ticker) {
      p <- prices
      s <- selected
      names(s)[2] <- names(p)[2] <- ticker
      ans <- allocate(s, p, lookback_periods = 6, min_periods = 4)
      unname(as.matrix(as.data.frame(ans)[-1]))
    }
    ref <- run("A")
    expect_true(all(ref[, 1] > 0 & ref[, 1] < .5))
    for (ticker in c("j", "col", "returns", "weights_vec", "symbol", "hrp_weights"))
      expect_equal(run(ticker), ref, info = ticker)
  }
  p <- data.frame(Date = prices$Date, equal_weight = 10:16, B = 10:16)
  s <- data.frame(Date = p$Date[7], equal_weight = 1, B = 1)
  expect_warning(w <- weight_by_risk_parity(s, p, "equal_risk", 6, 4), "equal weights")
  expect_equal(c(w$equal_weight, w$B), c(.5, .5))
})

test_that("ML weights and trades respect the cap with stock M", {
  p <- data.frame(Date = as.Date("2024-01-01") + 0:7, M = 10:17, B = 20:27)
  fit <- ml_backtest(list(price = p), make_labels(p, horizon = 1),
                     fit_fn = function(X, y) 1, predict_fn = function(m, X) X[1],
                     schedule = list(is = 4, oos = 2, step = 2),
                     selection = list(top_k = 1), weighting = list(method = "equal"),
                     caps = list(max_per_symbol = .1), prices = p)
  expect_equal(fit$weights$M, rep(0, 8))
  expect_equal(fit$weights$B, rep(c(0, .1), each = 4))
  expect_identical(unique(as.character(fit$backtest$transactions$Symbol)), "B")
})
