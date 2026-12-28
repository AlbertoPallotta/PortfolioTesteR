test_that("socket workers preserve scores, seeds, ordering and failures", {
  skip_on_cran()
  i <- 1:48
  prices <- data.frame(Date=as.Date("2021-01-01")+i,A=70+sin(i)+i/5,B=60+cos(i))
  builder <- function(prices, params, ...) {
    if (params$size < 0) stop("planted invalid row")
    w <- params$size + stats::runif(1,0,.01)
    data.frame(Date=prices$Date,A=w,B=1-w)
  }
  test <- function(cores) run_param_grid(prices,list(size=c(.4,-1,.8,.55)),builder,
                                        seed=35,n_cores=cores)
  set.seed(109)
  serial <- test(1)
  parallel <- test(2)
  expect_equal(serial$n_valid,3)
  expect_equal(parallel$workers_used,2L)
  expect_identical(serial$all_scores,parallel$all_scores)
  expect_identical(serial$best_idx,parallel$best_idx)
  expect_identical(serial$best_backtest$portfolio_values,parallel$best_backtest$portfolio_values)
  expect_match(parallel$all_results[[2]]$error,"planted invalid")
  expect_error(test(0),"n_cores")
  expect_error(test(1.5),"n_cores")
  wf <- function(cores) run_walk_forward(prices,list(size=c(.3,.5,.7)),builder,
    is_periods=24,oos_periods=8,n_cores=cores,seed=101)
  a <- wf(1)
  b <- wf(2)
  expect_equal(length(b$chosen_params),3L)
  expect_equal(b$workers_used,2L)
  expect_identical(a$chosen_params,b$chosen_params)
  expect_identical(a$optimization_summary,b$optimization_summary)
  expect_identical(a$oos_stitched,b$oos_stitched)
})
