test_that("volatility targeting matches price history to each decision", {
  d <- as.Date("2024-01-01") + 0:9
  prices <- data.frame(Date=d, A=c(1,1.01,1,1.01,1,1,1,1.5,1,1.5))
  w <- data.frame(Date=d[7:10], A=1)
  scale <- function(w,p) vol_target(w,p,lookback=3,target_annual=.1,periods_per_year=1)
  z <- scale(w, prices)
  expect_equal(z$A[4], .1/stats::sd(c(.5,-1/3,.5)))
  expect_equal(z$A+z$CASH, rep(1,4))
  altered <- prices
  altered$A[9:10] <- c(100,50)
  expect_equal(z$A[1:2],scale(w,altered)$A[1:2])
  expect_error(scale(w,prices[-7,]), "date")
  expect_error(scale(transform(w,A=.5,B=.5),prices),"assets")
  expect_equal(scale(transform(w,CASH=0),prices)$CASH,z$CASH)
  expect_equal(scale(data.frame(Date=d,A=1),prices)$A[1:3],rep(1,3))
})

test_that("row operations reject shifted dates and accept equal Date values", {
  d <- as.Date("2025-01-01") + 0:2
  x <- data.frame(Date=d,A=1,B=1)
  y <- transform(x, Date=Date+1)
  cfg <- list("1"=list(method="equal"))
  expect_error(combine_filters(x,y),"dates")
  expect_error(calc_distance(x,y),"dates")
  expect_error(limit_positions(x,1,y),"dates")
  expect_error(weight_by_regime(x,data.frame(Date=y$Date,regime=1),cfg),"dates")
  expect_error(weight_by_regime(x,rep(1L,3),cfg,signal_df=y),"dates")
  expect_error(weight_by_regime(x,rep(1L,3),cfg,strategy_timeframe_data=y),"dates")
  y <- data.frame(Date=d, regime=c(TRUE,FALSE,TRUE))
  storage.mode(y$Date) <- "integer"
  storage.mode(x$Date) <- "double"
  expect_equal(apply_regime(x,y,.3)$A,c(1,.3,1))
  x$A <- c(4,5,7)
  for(method in c("forward_fill","nearest","interpolate")) {
    z <- align_to_timeframe(x,rev(d),method)
    expect_equal(z$Date,rev(d))
    expect_equal(z$A,c(7,5,4))
  }
})

test_that("regime rules resolve by name even with nonconsecutive codes", {
  d <- as.Date("2025-01-01") + 0:1
  s <- data.frame(Date=d,A=1,B=1)
  signals <- data.frame(Date=d,A=3,B=1)
  configs <- list("20"=list(method="signal"),"10"=list(method="equal"))
  allocate <- function(cfg) weight_by_regime(s,c(10L,20L),cfg,signals)$A
  expect_equal(allocate(configs),c(.5,.75))
  expect_equal(allocate(rev(configs)),c(.5,.75))
  expect_equal(weight_by_regime(s,c(1L,2L),setNames(configs,c("2","1")),signals)$A,c(.5,.75))
  regimes <- create_regime_buckets(c(1,3),2)
  expect_equal(weight_by_regime(s,regimes,setNames(configs,c("high","low")),signals)$A,c(.5,.75))
})

test_that("blends keep cash unless reinvestment is explicit", {
  d <- as.Date("2025-01-01") + 0:2
  a <- data.frame(Date=d,A=c(.3,1,0),B=0)
  b <- data.table::data.table(Date=d,A=0,B=c(.3,0,0))
  res <- combine_weights(list(a,b),c(.6,.4))
  expect_equal(res$A,c(.18,.6,0))
  expect_equal(res$B,c(.12,0,0))
  full <- combine_weights(list(a,b),c(.6,.4),fully_invest=TRUE)
  expect_equal(full$A,c(.6,1,0))
  expect_equal(full$B,c(.4,0,0))
  expect_error(combine_weights(list(a,b),c(1,Inf)),"finite")
})

test_that("unavailable stocks and missing returns stay unavailable", {
  d <- as.Date("2025-01-01") + 0:5
  scores <- data.frame(Date=d,A=1,B=2)
  eligible <- data.frame(Date=d,A=TRUE,B=NA)
  z <- filter_top_n_where(scores,2,eligible)
  expect_named(z,c("Date","A","B"))
  expect_equal(z$B,rep(0,6))
  expect_equal(filter_top_n_where(scores,1,eligible,2)$A,rep(0,6))
  p <- data.frame(Date=d,X=c(80,90,NA,100,80,110),Index=c(100,110,90,100,80,120))
  expect_true(all(is.na(calc_rolling_correlation(p,"Index",5,5)$X)))
  expect_true(all(is.na(calc_rolling_correlation(p[1:5,],"Index",6,4)$X)))
  expected <- stats::cor(c(90/80-1,80/100-1,110/80-1),c(.1,-.2,.5))
  expect_equal(calc_rolling_correlation(p,"Index",5,3)$X[6],expected)
})

test_that("normalisation preserves fractions and handles ties and long lags", {
  d <- as.Date("2025-01-01") + 0:1
  i <- data.frame(Date=d,A=c(1L,3L),B=c(2L,1L))
  expect_equal(transform_scores(i)$A,c(-1,1)/sqrt(2))
  w <- data.frame(Date=d,A=c(1L,0L),B=c(1L,0L))
  expect_equal(carry_forward_weights(w)$A,c(.5,.5))
  tied <- data.frame(Date=d,A=1,B=c(1,NA_real_))
  expect_equal(transform_scores(tied,"rank")$A,c(.5,.5))
  expect_equal(combine_scores(list(tied,tied),"rank_avg")$A,c(.5,.5))
  expect_equal(combine_scores(list(i,tied),"weighted",c(1,0))$B,as.numeric(i$B))
  expect_true(all(is.na(panel_lag(i,3)$A)))
  expect_equal(nrow(panel_lag(i,2)),2)
  buckets <- bucket_returns(tied,i,2L)
  expect_equal(sum(is.finite(c(buckets$B1[1],buckets$B2[1]))),1)
})

test_that("percentile regimes use only the history available on each row", {
  a <- c(1:5,0,0,0,0)
  b <- c(1:5,6,7,8,9)
  groups <- function(x) create_regime_buckets(x,50,use_percentiles=TRUE)
  expect_identical(groups(a)[1:5],groups(b)[1:5])
  expect_identical(groups(a)[1:5],groups(a[1:5]))
  expect_true(all(as.character(create_regime_buckets(rep(1,5),c(25,75),use_percentiles=TRUE))=="low"))
  expect_equal(as.character(create_regime_buckets(b,50,use_percentiles=TRUE,
               percentile_scope="full_sample")),rep(c("low","high"),c(5,4)))
  expect_true(is.na(groups(c(NA_real_,1))[1]))
})

test_that("weekly conversion leaves the caller's table unchanged", {
  p <- data.table::data.table(Date=as.Date("2025-01-06")+0:4,A=1:5)
  original <- data.table::copy(p)
  expect_equal(convert_to_nweeks(p)$A,5)
  expect_identical(p,original)
  expect_equal(convert_to_nweeks(p,2)$A,5)
  expect_identical(p,original)
})

test_that("unconverged ICA is rejected and ERC solves the risk budget", {
  failed <- function() { cat("No convergence after 1000 steps\n"); diag(2) }
  expect_error(.pt_fit_gogarch(failed,list()),"No convergence")
  expect_equal(.pt_fit_gogarch(function() diag(2),list()),diag(2))
  C <- matrix(c(4,.3,.3,1),2)
  w <- .pt_erc_coordinate(C,c(.5,.5))
  rc <- w*as.numeric(C%*%w)
  expect_equal(rc/sum(rc), c(.5,.5),tolerance=1e-7)
  expect_equal(sum(w),1)
})
