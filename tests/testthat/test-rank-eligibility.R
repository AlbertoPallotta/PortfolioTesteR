test_that("unrestricted ranking uses selected finite scores in either direction", {
  x <- rbind(positive = c(4, 2, 1), mixed = c(-8, -3, 2),
             zero = c(-2, 0, 3), negative = c(-8, -3, -2),
             tied = c(-3, -3, 0), zeros = c(0, 0, 0),
             missing = c(-1, 0, NA), excluded = c(-2, 1, 2),
             single = c(NA, -1, NA), empty = c(NA, NaN, NA),
             none_selected = c(-1, 0, 2), scaled = c(-3, 1, 2))
  s <- matrix(1, nrow(x), 3, dimnames = dimnames(x))
  s["excluded", 1] <- 0
  s["none_selected", ] <- 0
  s["scaled", ] <- .3
  panel <- function(m) data.frame(Date = as.Date("2024-01-01") + seq_len(nrow(m)),
                                  A = m[, 1], j = m[, 2], C = m[, 3], row.names = NULL)
  values <- function(d) unname(as.matrix(as.data.frame(d)[-1]))
  selected <- panel(s)
  scores <- panel(x)
  for (ascending in c(TRUE, FALSE)) for (method in c("linear", "exponential")) {
    default <- weight_by_rank(selected, scores, method, ascending)
    legacy <- weight_by_rank(selected, scores, method, ascending, positive_only = TRUE)
    unrestricted <- function(m) weight_by_rank(selected, panel(m), method, ascending,
                                              positive_only = FALSE)
    w <- unrestricted(x)
    expect_identical(default, w)
    expect_identical(w$Date, scores$Date)
    expect_equal(values(w), values(unrestricted(x + 10)))
    expect_true(all(is.finite(values(w)) & values(w) >= 0))
    # Reference ranks count strictly better scores and half of tied peers.
    for (positive in c(TRUE, FALSE)) {
      expected <- matrix(0, nrow(x), ncol(x))
      for (i in seq_len(nrow(x))) {
        keep <- s[i, ] > 0 & is.finite(x[i, ])
        if (positive) keep <- keep & x[i, ] > 0
        if (!any(keep)) next
        z <- x[i, keep]
        ahead <- vapply(z, function(v) {
          sum(if (ascending) z < v else z > v) + (sum(z == v) - 1) / 2
        }, numeric(1))
        points <- if (method == "linear") length(z) - ahead else 2^(-ahead)
        expected[i, keep] <- s[i, keep] * points / sum(points)
      }
      expect_equal(values(if (positive) legacy else default), expected)
    }
  }
})

test_that("zero remains eligible while nonfinite values and missing selections do not", {
  scores <- data.frame(Date = as.Date("2024-01-05"), A = Inf, B = -Inf, C = 0, D = -4)
  selected <- data.frame(Date = scores$Date, A = 1, B = 1, C = 1, D = NA_real_)
  w <- weight_by_rank(selected, scores)
  expect_equal(as.numeric(as.data.frame(w)[1, -1]), c(0, 0, 1, 0))
  for (bad in list(NA, 0, NULL, c(TRUE, FALSE))) {
    expect_error(weight_by_rank(selected, scores, positive_only = bad), "positive_only")
  }
})

test_that("lowest scores receive the largest weights unless the positive rule excludes them", {
  scores <- data.frame(Date = as.Date("2024-01-05"), A = -.08, B = -.03, C = .02, D = .06)
  selected <- filter_top_n(scores, n = 3, ascending = TRUE)
  values <- function(w) as.numeric(as.data.frame(w)[1, -1])
  expect_equal(values(weight_by_rank(selected, scores, ascending = TRUE)), c(3, 2, 1, 0) / 6)
  expect_equal(values(weight_by_rank(selected, scores, "linear", TRUE, TRUE)), c(0, 0, 1, 0))
  expect_equal(values(weight_by_signal(selected, scores)), c(0, 0, 1, 0))
})

test_that("regime rank rules allow the previous eligibility rule per regime", {
  scores <- data.frame(Date = as.Date("2024-01-02") + 0:2, A = -.08, B = c(.02, .02, 0))
  selected <- data.frame(Date = scores$Date, A = .3, B = .3)
  rules <- list(all_scores = list(method = "rank"),
                rising_only = list(method = "rank", positive_only = TRUE))
  w <- weight_by_regime(selected, c("all_scores", "rising_only", "rising_only"),
                        rules, scores)
  expect_equal(w$A, c(.1, 0, 0))
  expect_equal(w$B, c(.2, .3, 0))
})
