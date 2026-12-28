test_that("a later volatility failure cannot replace earlier or fractional allocations", {
  d <- as.Date("2024-01-01")+0:5
  p <- data.frame(Date=d,A=c(10,11,12,10,10,12),B=c(10,12,9,11,13,12))
  s <- data.frame(Date=d[3:6],A=c(0,0,1,.3),B=c(1,1,1,.3))
  cfg <- list(flat=list(method="equal"),risk=list(method="volatility",
    lookback_periods=2,weighting_method="inverse_variance"))
  calc <- function(px, i=1:4) {
    invisible(capture.output(out <- weight_by_regime(s[i,],c("flat","flat","risk","risk")[i],
      cfg,vol_timeframe_data=px)))
    out
  }
  good <- calc(p)
  expect_equal(good$A[3], 0.05550737,tolerance=1e-6)
  p$A[6] <- 10
  expect_warning(bad <- calc(p),"2024-01-06")
  expect_equal(bad[1:3,],good[1:3,])
  expect_equal(bad$A[4],.15)
  expect_equal(bad$B[4],.15)
  expect_warning(first <- calc(p,4L),"2024-01-06")
  expect_equal(first$A,.15)
  no_history <- function(n) {
    x <- data.frame(Date=d[c(1,5)],A=1,B=1)
    invisible(capture.output(out <- weight_by_regime(x[1:n,],rep("risk",n),cfg,
                                                      vol_timeframe_data=p[-1,])))
    out$A[1]
  }
  expect_warning(short <- no_history(1),"2024-01-01")
  expect_warning(long <- no_history(2),"2024-01-01")
  expect_equal(short,.5)
  expect_equal(short,long)
})

test_that("risk calculations reject disorder before computing close-to-close returns", {
  d <- as.Date("2024-01-01")+0:4
  prices <- data.frame(Date=d,A=c(100,101,103,102,105),B=c(100,99,104,101,100))
  s <- data.frame(Date=d[4],A=1,B=1)
  cfg <- list(a=list(method="volatility",lookback_periods=3))
  for (p in list(prices[c(1,2,5,3,4),],prices[c(1,2,2,4,5),])) {
    expect_error(weight_by_volatility(s,p,s,3),"dates")
    expect_error(weight_by_hrp(s,p,lookback_periods=3,min_periods=3),"dates")
    expect_error(weight_by_risk_parity(s,p,lookback_periods=3,min_periods=3),"dates")
    expect_error(weight_by_regime(s,"a",cfg,vol_timeframe_data=p),"dates")
  }
  changed <- prices
  changed$A[5] <- 220
  expect_equal(weight_by_volatility(s,prices,s,3),weight_by_volatility(s,changed,s,3))
})

test_that("group counts are independent of fractions in pooled fits and grid searches", {
  d <- as.Date("2024-01-01")+0:5
  g <- data.frame(Symbol=c("A","B","C"), Group=c("X","X","Y"))
  prices <- data.frame(Date=d,A=c(10,11,10,10,11,11),B=c(10,11,10,10,12,12),
                       C=c(10,9,10,10,13,13))
  scores <- data.frame(Date=d,A=3,B=2,C=1)
  fit <- function(X,y) 1
  pred <- function(m,X) X[,1]
  y <- make_labels(prices,1)
  sch <- list(is=3,oos=3,step=3)
  caps <- list(max_per_symbol=1,max_per_group=.4)
  args <- list(features_list=list(scores),fit_fn=fit,predict_fn=pred,schedule=sch,
               group_map=g,caps=caps,transform="none",selection=list(top_k=3),
               weighting=list(method="equal"))
  direct <- do.call(ml_backtest,c(args,list(labels=y,prices=prices)))$weights
  multi <- function(args) do.call(ml_backtest_multi,
    c(args,list(prices_weekly=prices,horizons=1)))$H1w$weights
  expect_equal(multi(args),direct)
  expect_equal(as.numeric(direct[4,-1]),c(.2,.2,.4))
  expect_error(cap_exposure(direct,caps=caps),"group_map")
  expect_error(cap_exposure(direct,caps=caps,group_map=g[-2,]),"B")
  expect_error(cap_exposure(direct,caps=caps,group_map=c(A="X",B="",C="Y")),"B")
  expect_error(select_top_k_scores_by_group(scores,2,g,.4),"count")
  args$group_map <- NULL
  expect_error(multi(args),"group_map")
  args$group_map <- g
  args$selection$max_per_group <- 1L
  expect_equal(as.numeric(multi(args)[4,-1]),c(.4,0,.4))
  grid <- list(top_k=3,temperature=10,method="equal",transform="none")
  sweep <- function(bps,params) wf_sweep_tabular(list(scores),y,prices,fit,pred,sch,
      grid=params,caps=caps,group_map=g,freq=3,cost_bps=bps)$annret_mean
  expect_equal(sweep(0,grid),.18)
  expect_equal(sweep(100,grid),.17132)
  grid$max_per_group <- 1L
  expect_equal(sweep(0,grid),.16)
})

test_that("a repeated feature date cannot displace later scores", {
  d <- as.Date("2024-01-01")+0:5
  x <- data.frame(Date=d,A=1:6,B=2,C=1)
  duplicate <- list(x[c(1,2,2,3:6),])
  y <- make_labels(x,1)
  fit <- function(X,y) 1
  pred <- function(m,X) X[,1]
  tab <- function(z) roll_fit_predict(z,y,fit,pred,3,3,3)
  seq_fit <- function(z) roll_fit_predict_seq(z,y,steps=1,fit_fn=fit,predict_fn=pred,
         is_periods=3,oos_periods=3,step=3,min_train_samples=1)
  expect_equal(tab(list(x))$A[4:6],4:6)
  expect_equal(seq_fit(list(x))$A[4:6],4:6)
  expect_error(tab(duplicate),"unique")
  expect_error(seq_fit(duplicate),"unique")
  expect_error(.align_features_labels(duplicate,y),"unique")
})

test_that("stitched equity includes entry charges and uses the first valuation date", {
  d <- as.Date(c("2024-01-01","2024-07-01","2025-01-01"))
  p <- data.frame(Date=d,A=c(10,11,12))
  b <- run_backtest(p,data.frame(Date=d,A=1),1000)
  z <- wf_stitch(list(b),1000)
  expect_equal(z$Date,d)
  expect_equal(z$Value,c(1000,1100,1200))
  expect_equal((z$Value[3]/z$Value[1])^(365.25/as.numeric(diff(range(z$Date))))-1,
               backtest_metrics(b)$annualized_return)
  net <- run_backtest(p,data.frame(Date=d,A=.5),1000,rebalance=d[1],commission_bps=100)
  expect_equal(wf_stitch(list(net),1000)$Value,c(1000,1045,1095))
  overlap <- wf_stitch(list(net,net),1000)
  expect_equal(overlap$Date,d)
  expect_equal(overlap$Value,1000*c(1,1.045,1.095)^2)
})
