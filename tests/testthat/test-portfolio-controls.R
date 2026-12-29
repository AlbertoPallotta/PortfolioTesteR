test_that("labels retain original endpoints and reject unknown availability", {
  p <- data.frame(Date = as.Date("2020-01-01") + 0:11, A = 100 + 1:12)
  y <- make_labels(p, 3)
  expect_equal(attr(y, "label_end_dates")$LabelEnd[1:9], p$Date[4:12])
  expect_true(all(is.na(attr(y, "label_end_dates")$LabelEnd[10:12])))
  expect_true(all(is.na(make_labels(p, 20)$A)))
  expect_error(make_labels(p, 0), "integer")
  custom <- data.frame(Date = p$Date, A = seq_len(12))
  expect_error(roll_fit_predict(list(x = custom), custom, function(X,y) NULL,
                               function(m,X) 0, 5, 1, 1), "availability is unknown")
})

test_that("tabular grouping modes exclude labels unavailable on sparse grids", {
  p <- data.frame(Date = as.Date("2020-01-01") + 0:13, A = 101:114, B = 151:164)
  y <- make_labels(p, 3)
  f <- data.frame(Date = p$Date, A = 1:14, B = 1:14)
  f <- f[-3, ]
  for (group in c("pooled", "per_symbol", "per_group")) {
    seen <- list()
    fit <- function(X, y) { seen[[length(seen)+1L]] <<- X; list(value = mean(y)) }
    predict <- function(m, X) rep(m$value, nrow(X))
    gmap <- data.frame(Symbol = c("A", "B"), Group = c("G1", "G2"))
    s <- roll_fit_predict(list(f), y, fit, predict, 5, 1, 1,
                         group = group, group_map = gmap)
    # First training cutoff is original row 6; matured rows <=3, but row3
    # is absent from features, leaving only 1 and 2, not aligned-grid row3.
    count <- if (group == "pooled") 1L else 2L
    for (j in seq_len(count)) expect_lte(max(seen[[j]]), 2)
    changed <- data.table::copy(y)
    changed$A[4:14] <- 999; changed$B[4:14] <- -999
    s2 <- roll_fit_predict(list(f), changed, fit, predict, 5, 1, 1,
                          group = group, group_map = gmap)
    expect_equal(s[6, ], s2[6, ])
  }
})

test_that("sequence fits use matured labels before normalising", {
  p <- data.frame(Date = as.Date("2020-01-01") + 0:17, A = 101:118)
  y <- make_labels(p, 3)
  f <- data.frame(Date = p$Date, A = 1:18)
  seen <- list()
  fit <- function(X,y) { seen[[length(seen)+1L]] <<- X; list(mean = mean(y)) }
  pred <- function(m,X) rep(m$mean,nrow(X))
  roll_fit_predict_seq(list(f), y, steps=2, horizon=3, fit_fn=fit,
    predict_fn=pred, is_periods=4, oos_periods=1, step=1,
    min_train_samples=1, normalize="none")
  expect_lte(max(seen[[1]]), 2)
})

test_that("caps survive upward normalisation and cash is residual", {
  w <- data.frame(Date=as.Date("2020-01-01"), A=.8, B=.1, C=.1)
  groups <- data.frame(Symbol=c("A","B","C"), Group=c("G","G","H"))
  original <- serialize(w,NULL)
  z <- cap_exposure(w, max_per_symbol=.2, group_map=groups,
                    max_per_group=.3, renorm=TRUE, cash_col="CASH")
  expect_lte(max(as.matrix(z[, c("A","B","C"), with=FALSE])), .2+1e-12)
  expect_lte(z$A+z$B,.3+1e-12)
  expect_equal(sum(as.matrix(z[, -1])),1)
  expect_gt(z$CASH,0)
  expect_identical(serialize(w,NULL), original)
  expect_error(cap_exposure(w,max_per_symbol=-1),"non-negative")
})

test_that("fractional regime exposure survives allocation", {
  d <- as.Date("2020-01-01") + 0:3
  sel <- data.frame(Date=d,A=1,B=1)
  masked <- apply_regime(sel,c(TRUE,FALSE,FALSE,TRUE),partial_weight=.25)
  signal <- data.frame(Date=d,A=2,B=1)
  for (w in list(weight_equally(masked), weight_by_signal(masked,signal),
                 weight_by_rank(masked,signal)))
    expect_equal(rowSums(as.matrix(w[, -1])), c(1,.25,.25,1))
  expect_error(apply_regime(sel,data.frame(Date=rev(d), regime=TRUE)),"dates")
})

test_that("costs include initial deployment, cash switches and price drift", {
  d <- as.Date("2020-01-01") + 0:3
  p <- data.frame(Date=d,A=100,B=100)
  w <- data.frame(Date=d,A=c(1,0,0,1),B=c(0,1,0,0))
  r <- portfolio_returns(w,p,10)
  # Initial purchase 1, full switch 2, liquidation 1, re-entry 1.
  expect_equal(prod(1+r$ret), .999*.998*.999*.999, tolerance=1e-12)
  expect_equal(portfolio_returns(w,p,0)$ret,rep(0,3))
  expect_error(portfolio_returns(w,p[-1,],10),"identical dates")
  p <- data.frame(Date=d[1:2],A=c(100,200),B=100)
  w <- data.frame(Date=d[1:2],A=.5,B=.5)
  expect_equal(portfolio_returns(w,p,10)$ret, 1.5*(1-.001/3)*.999-1)
})

test_that("executed turnover counts drift rebalancing and cash transitions", {
  d <- as.Date("2020-01-01") + 0:3
  p <- data.frame(Date=d,A=c(100,200,200,200),B=100)
  w <- data.frame(Date=d,A=c(.5,.5,0,.5),B=c(.5,.5,0,.5))
  b <- run_backtest(p,w,initial_capital=2400)
  t <- PortfolioTesteR:::.pt_executed_turnover(b)
  expect_equal(t$turnover, c(1,1/3,1,1),tolerance=1e-12)
  expect_equal(PortfolioTesteR:::.pt_net_returns(rep(0,4),.001*t$turnover),
               -.001*t$turnover)
})

test_that("risk parity solves actual risk contributions and warns on aliases", {
  C <- matrix(c(.04,.01,.01,.09),2)
  w <- PortfolioTesteR:::calculate_erc_weights(C,c("A","B"))
  rc <- as.numeric(w*(C%*%w))
  expect_equal(sum(w),1); expect_true(all(w>0))
  expect_equal(rc[1],rc[2],tolerance=1e-6)
  expect_equal(w,c(.6,.4),tolerance=1e-5)
  expect_error(PortfolioTesteR:::calculate_erc_weights(matrix(1,2,2),c("A","B")),"positive-definite")
})

test_that("engine rejects unsupported inputs and reports no actual trades", {
  p <- data.frame(Date=as.Date("2020-01-01")+0:3,A=100)
  for (value in c(-1, NA, Inf, 1.1)) {
    w <- data.frame(Date=p$Date,A=value)
    expect_error(run_backtest(p,w),"Weights")
  }
  w <- data.frame(Date=p$Date,A=.5)
  b <- run_backtest(p,w,initial_capital=10) # cannot buy one share
  expect_true(is.na(b$first_trade_idx)); expect_true(is.na(b$first_trade_date))
  expect_equal(b$active_periods,0); expect_equal(b$warmup_periods,4)
  expect_equal(b$total_return,0)
  expect_output(print(b),"No trades executed")
  expect_no_error(summary(b))
  expect_no_error(backtest_metrics(b))
  expect_true(all(is.na(calc_momentum(p,2)$A[1:2])))
})

test_that("heatmap labels match every original row-column coordinate", {
  got <- NULL
  local_mocked_bindings(text=function(x,y,labels,...) {got <<- data.frame(x,y,labels)},
                        .package="graphics")
  tmp <- tempfile(fileext=".pdf"); grDevices::pdf(tmp)
  on.exit({grDevices::dev.off(); unlink(tmp)},add=TRUE)
  z <- matrix(c(1,7,3,9,2,6),nrow=2)
  PortfolioTesteR:::.draw_heatmap_grid(list(z=z,zlim=range(z)), label_cells=TRUE)
  expect_equal(as.numeric(got$labels), z[cbind(got$y,got$x)])
})

test_that("standalone turnover caps preserve the bound and cash", {
  w <- data.frame(Date=as.Date("2020-01-01")+0:3,A=c(1,1,0,0),B=0)
  z <- cap_turnover(w,.2)
  # Include the change in cash on initial investment and on exit.
  expect_equal(z$A,c(.2,.4,.2,0))
  full <- cbind(z$A,z$B,1-z$A-z$B)
  changes <- .5*rowSums(abs(full-rbind(c(0,0,1),full[-4,])))
  expect_true(all(changes<=.2+1e-12))
  expect_equal(cap_turnover(w,0)$A,rep(0,4))
  expect_error(cap_turnover(w,-1),"max_turnover")
})

test_that("partial named caps only constrain named assets without mutating maps", {
  w <- data.frame(Date=as.Date("2020-01-01"),A=.6,B=.4)
  z <- cap_exposure(w,max_per_symbol=c(A=.1))
  expect_equal(z$A,.1); expect_equal(z$B,.4)
  g <- data.table::data.table(Symbol=c("A","B"),Group="G")
  before <- data.table::copy(g)
  cap_exposure(w,group_map=g,max_per_group=.5)
  expect_equal(g,before)
})

test_that("collector distinguishes actual ledger costs from the legacy proxy", {
  d <- as.Date("2020-01-01")+0:3
  p <- data.frame(Date=d,A=c(100,200,200,200),B=100)
  w <- data.frame(Date=d,A=c(.5,.5,0,.5),B=c(.5,.5,0,.5))
  b <- run_backtest(p,w,initial_capital=2400)
  wrapper <- list(H1w=list(backtest=b,weights=w,
                          scores=data.table::data.table(Date=d,A=1,B=2)))
  args <- list(bt_pooled_list=wrapper,bt_neutral_list=wrapper,prices=p,
               horizons=1,split_date=d[3],cost_bps=10,ic_roll_window=2)
  out <- do.call(pt_collect_results,args)
  expect_equal(out$H1w$turnover_neutral$turnover,c(1,1/3,1,1))
  net <- out$H1w$cost_sweep_neutral[Net==TRUE]
  expect_equal(net$total_return,1.5*.999*(1-.001/3)*.999*.999-1)
  old <- do.call(pt_collect_results,c(args,list(turnover_method="legacy_target")))
  expect_equal(old$H1w$turnover_neutral$turnover,c(.5,0,0))
  expect_equal(old$H1w$cost_sweep_neutral[Net==TRUE]$total_return,1.5*.9995-1)
  proxy <- do.call(pt_collect_results,c(args,list(turnover_method="target")))
  expect_equal(proxy$H1w$turnover_neutral$turnover,c(1,0,1,1))
})

test_that("forward CV excludes future blocks and unmatured outer-IS outcomes", {
  p <- data.frame(Date=as.Date("2020-01-01")+0:29,A=100+1:30,B=120+1:30)
  y <- make_labels(p,3)
  y$A <- y$B <- 1:30 # identifiable outcomes, retain endpoint metadata
  f <- data.frame(Date=p$Date,A=1:30,B=1:30)
  # Capture labels sent to fits and their validation predictions' inverse scale.
  seen <- list()
  fit <- function(X,y) { seen[[length(seen)+1]] <<- y; list(mean=mean(y)) }
  pred <- function(m,X) rep(m$mean,nrow(X))
  a <- cv_tune_seq(list(f),y,1,20,steps_grid=2,horizon=3,fit_fn=fit,
                   predict_fn=pred,k=3,purge=0,embargo=0,metric="rmse")
  expect_gt(length(seen),0)
  expect_true(all(vapply(seen,max,0)<=17))
  changed <- data.table::copy(y); changed$A[18:30] <- changed$B[18:30] <- 100000
  b <- cv_tune_seq(list(f),changed,1,20,steps_grid=2,horizon=3,fit_fn=fit,
                   predict_fn=pred,k=3,purge=0,embargo=0,metric="rmse")
  expect_equal(a,b)
  # First fold has no earlier training data. The two later fits end before
  # their validation blocks, leaving the full three-period label horizon.
  expect_equal(vapply(seen[1:2],max,0),c(3,8))
})

test_that("all risk weighting paths retain fractional target exposure", {
  set.seed(12)
  d <- as.Date("2020-01-01")+0:39
  p <- data.frame(Date=d,A=100*cumprod(1+rnorm(40,0,.01)),
                   B=100*cumprod(1+rnorm(40,0,.02)))
  sel <- data.frame(Date=d,A=.25,B=.25)
  outs <- list(weight_by_volatility(sel,p,lookback_periods=5),
               weight_by_hrp(sel,p,lookback_periods=10,min_periods=5),
               weight_by_risk_parity(sel,p,lookback_periods=10,min_periods=5))
  for (w in outs) expect_equal(rowSums(as.matrix(w[,-1])),c(rep(0,5),rep(.25,35)))
  expect_warning(weight_by_risk_parity(sel,p,lookback_periods=10,min_periods=5,
                                     method="max_div"),"deprecated alias")
})

test_that("drawdown includes first-interval loss and ignores unavailable rows consistently", {
  r <- data.frame(Date=as.Date("2020-01-01")+0:2,ret=c(-.1,NA,0))
  m <- perf_metrics(r)
  expect_equal(m$max_drawdown,-.1)
  expect_equal(m$total_return,-.1)
})

test_that("ridge options override defaults without duplicates", {
  skip_if_not_installed("glmnet")
  set.seed(42)
  X <- matrix(rnorm(120),nrow=30); y <- X[,1] + rnorm(30,0,.1)
  m <- ml_make_model("ridge",nfolds=3)
  expect_length(m$predict(m$fit(X,y),X),30)
  expect_error(ml_make_model("ridge",alpha=.5),"requires alpha=0")
})

test_that("tiny reporting risk denominators are unavailable", {
  p <- data.frame(Date=as.Date("2020-01-01")+0:5,A=100)
  b <- run_backtest(p,data.frame(Date=p$Date,A=1))
  b$portfolio_values <- 100000*cumprod(1+c(0,1e-14,2e-14,1e-14,2e-14,1e-14))
  expect_true(is.na(backtest_metrics(b)$sharpe_ratio))
})

check_position_columns <- function(n, slots) {
  old <- options(datatable.alloccol = slots)
  on.exit(options(old), add = TRUE)
  symbols <- sprintf("S%04d", rev(seq_len(n)))
  dates <- as.Date("2024-01-01") + 0:1
  prices <- data.frame(Date = dates, matrix(10L, 2, n))
  names(prices)[-1] <- symbols

  # Move the whole portfolio from the first stock to the last.
  targets <- matrix(0, 2, n, dimnames = list(NULL, symbols))
  targets[1, 1] <- targets[2, n] <- 1
  weights <- data.frame(Date = dates, targets)
  result <- run_backtest(prices, weights, initial_capital = 100)

  expect_identical(names(result$positions), c("Date", symbols))
  expect_identical(result$positions$Date, dates)
  expect_identical(as.matrix(as.data.frame(result$positions)[-1]), 10 * targets)
  expect_identical(result$cash, c(0, 0))
  expect_identical(result$portfolio_values, c(100, 100))
}

test_that("positions grow beyond a small column reserve", {
  check_position_columns(n = 5L, slots = 2L)
})

test_that("positions retain every holding and its order beyond 1024 assets", {
  check_position_columns(n = 1050L, slots = 1024L)
})
