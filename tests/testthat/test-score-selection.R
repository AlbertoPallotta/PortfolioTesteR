test_that("a single selection date gives independent weights for each stock", {
  x <- data.frame(Date = as.Date("2024-01-05"), A = 0.12, B = 0.25, C = 0.18)
  selected <- filter_by_metric(x, "below", 0.20)
  expect_identical(as.data.frame(selected),
                   data.frame(Date = x$Date, A = TRUE, B = FALSE, C = TRUE))
  weights <- weight_equally(selected)
  expect_equal(c(weights$A, weights$B, weights$C), c(0.5, 0, 0.5))

  history <- rbind(x, data.frame(Date = x$Date + 3, A = 0.22, B = 0.18, C = 0.20))
  mask <- filter_by_metric(data.table::as.data.table(history), "below", 0.20)
  expect_identical(mask$Date, history$Date)
  expect_identical(mask$A, c(TRUE, FALSE))
  expect_identical(mask$B, c(FALSE, TRUE))
  expect_identical(mask$C, c(TRUE, FALSE))
})

test_that("the minimum fills only the shortfall with the nearest finite values", {
  x <- data.frame(Date = as.Date("2024-01-05"), A = 0.12, B = 0.90,
                  C = 0.21, D = 0.30, E = NA_real_, F = Inf)
  picks <- function(mask) names(mask)[-1][unlist(as.data.frame(mask)[-1])]
  expect_identical(picks(filter_by_metric(x, "below", 0.20)), "A")
  expect_identical(picks(filter_by_metric(x, "below", 0.20, min_qualified = 2)),
                   c("A", "C"))
  expect_identical(picks(filter_by_metric(x, "above", 0.50, min_qualified = 2)),
                   c("B", "D"))
  expect_identical(picks(filter_by_metric(x, "above", 0.20, min_qualified = 2)),
                   c("B", "C", "D"))
  expect_identical(picks(filter_by_metric(x, "between", 0.21, 0.30)), c("C", "D"))
  expect_identical(picks(filter_by_metric(x, "between", 0.21, 0.30, 3)),
                   c("A", "C", "D"))
  expect_identical(picks(filter_by_metric(x, "below", 0.1, min_qualified = 6)),
                   c("A", "B", "C", "D"))
  expect_error(filter_by_metric(x, "between", 0.10), "threshold2")
  expect_error(filter_by_metric(x, "between", 0.30, 0.20), "threshold2")
  expect_error(filter_by_metric(x, "below", NA_real_), "threshold")
  expect_error(filter_by_metric(x, "above", 0.1, min_qualified = -1), "min_qualified")
})

test_that("a top-k cutoff honours the requested tie method", {
  x <- data.frame(Date = as.Date("2024-01-05"), A = 3, B = 2, C = 2,
                  D = NA_real_, E = Inf)
  selected <- function(...) {
    mask <- select_top_k_scores(x, k = 2, ...)
    names(mask)[-1][unlist(as.data.frame(mask)[-1])]
  }
  expect_identical(selected(), c("A", "B"))
  expect_identical(selected(ties = "last"), c("A", "C"))
  expect_identical(selected(ties = "average"), "A")
  expect_identical(selected(ties = "min"), c("A", "B", "C"))
  expect_identical(selected(ties = "max"), "A")
  expect_false(any(unlist(as.data.frame(select_top_k_scores(x, 0))[-1])))
  expect_error(select_top_k_scores(x, -1), "k")
  expect_error(select_top_k_scores(x, 1.5), "k")
  expect_error(selected(ties = "unknown"), "arg")
})

test_that("stock names do not override the calculated scores or targets", {
  days <- as.Date("2024-01-04") + 0:1
  x <- data.frame(Date = days, A = c(1, 2), v = c(2, 1), B = 3)
  ranks <- transform_scores(x, method = "rank")
  expect_equal(ranks$A, c(0, 0.5))
  expect_equal(ranks$v, c(0.5, 0))
  expect_equal(ranks$B, c(1, 1))
  expect_equal(as.data.frame(rank_scores(x)), as.data.frame(ranks))
  blend <- combine_scores(list(x, x))
  expect_equal(as.data.frame(blend), x)
  expect_equal(as.data.frame(combine_scores(list(x[1, ], x[1, ]))), x[1, ])

  named <- data.frame(Date = days, A = c(0.21, 0.12), keep = c(0.12, 0.22))
  mask <- filter_by_metric(named, "below", 0.20)
  expect_identical(mask$A, c(FALSE, TRUE))
  expect_identical(mask$keep, c(TRUE, FALSE))
  targets <- data.frame(Date = days, w = c(0.4, 0), last = c(0.6, 0))
  filled <- carry_forward_weights(targets)
  expect_equal(filled$w, c(0.4, 0.4))
  expect_equal(filled$last, c(0.6, 0.6))
})
