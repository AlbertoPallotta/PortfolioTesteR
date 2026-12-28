test_that("fractional regimes work on all three selection storage types", {
  dates <- as.Date("2026-01-01") + 0:4
  regimes <- c(TRUE, FALSE, FALSE, NA, TRUE)
  dated <- data.frame(Date = dates, regime = regimes)
  for (convert in list(as.logical, as.integer, as.numeric)) {
    sel <- data.frame(Date = dates, A = convert(c(1, 1, 0, 0, 0)),
                      B = convert(c(1, 1, 0, 1, 1)))
    for (input in list(sel, data.table::as.data.table(sel))) {
      original <- data.table::copy(input)
      expect_no_warning(reduced <- apply_regime(input, regimes, partial_weight = 0.30))
      expect_equal(reduced, apply_regime(input, dated, partial_weight = 0.30))
      expect_identical(reduced$Date, dates)
      expect_equal(reduced$A, c(1, .30, 0, 0, 0))
      expect_equal(reduced$B, c(1, .30, 0, .30, 1))
      weights <- weight_equally(reduced)
      expect_equal(weights$A, c(.5, .15, 0, 0, 0))
      expect_equal(weights$B, c(.5, .15, 0, .30, 1))
      expect_equal(apply_regime(input, regimes)$B, convert(c(1, 0, 0, 0, 1)))
      expect_identical(apply_regime(input, regimes, 1)$A, input$A)
      expect_identical(input, original)
    }
  }
})

test_that("one-row and mixed selections retain fractions across weighting steps", {
  sel <- data.frame(Date = as.Date("2026-01-01"), A = TRUE, B = 1L, C = 0)
  partial <- apply_regime(sel, FALSE, partial_weight = .3)
  expect_equal(as.numeric(unlist(partial[, -1])), c(.3, .3, 0))
  signals <- data.frame(Date = sel$Date, A = 2, B = 1, C = 7)
  for (w in list(weight_equally(partial), weight_by_signal(partial, signals),
                 weight_by_rank(partial, signals))) {
    expect_equal(w$A + w$B, .30)
    expect_equal(w$C, 0)
  }
  expect_equal(apply_regime(partial, FALSE, .5)$B, .15)
  expect_equal(apply_regime(sel, TRUE, .3)$A, TRUE)
})
