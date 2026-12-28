test_that("covariance optimisers solve known problems and obey final caps", {
  skip_if_not_installed("quadprog")
  d <- as.Date("2020-01-01")
  S <- data.frame(Date=d,A=1,B=1)
  C <- matrix(c(.04,.01,.01,.09),2,dimnames=list(c("A","B"),c("A","B")))
  w <- weight_by_minimum_variance(S,covariance=C,regularization=0)
  expect_equal(as.numeric(w[1,-1]),c(8/11,3/11),tolerance=1e-10)
  m <- weight_by_maximum_diversification(S,covariance=C,regularization=0)
  expect_equal(as.numeric(m[1,-1]),c(.6,.4),tolerance=1e-10)
  for(fun in list(weight_by_minimum_variance,weight_by_maximum_diversification)) {
    capped <- fun(S,covariance=C,max_per_symbol=c(A=.55,B=.8))
    expect_equal(sum(as.numeric(capped[1,-1])),1,tolerance=1e-10)
    expect_lte(capped$A,.55+1e-10)
    expect_error(fun(S,covariance=C,max_per_symbol=.4),"cannot accommodate")
    half <- S; half[,2:3] <- .5
    partial <- fun(half,covariance=C,max_per_symbol=.3)
    expect_equal(sum(as.numeric(partial[1,-1])),.5,tolerance=1e-10)
    expect_true(all(as.numeric(partial[1,-1])<=.3+1e-10))
    expect_warning(cash <- fun(S,covariance=C,max_per_symbol=.4,on_failure="cash"),"holding cash")
    expect_equal(sum(as.numeric(cash[1,-1])),0)
    expect_equal(attr(cash,"allocation_diagnostics")$status,"failed_cash")
  }
  singular <- C; singular[,] <- .04
  expect_error(weight_by_minimum_variance(S,covariance=singular,regularization=0),"positive definite")
  expect_equal(sum(as.numeric(weight_by_minimum_variance(S,covariance=singular)[1,-1])),1)
  expect_error(as_covariance_forecasts(list(C),d,fitted_through=d+1),"no later")
  expect_error(weight_by_minimum_variance(S,covariance=C,max_per_symbol=c(Z=.5)),"match unique")
})

test_that("maximum diversification agrees with an independent simplex search", {
  skip_if_not_installed("quadprog")
  C <- matrix(c(.04,.025,.004,.025,.09,.015,.004,.015,.0225),3,
              dimnames=list(LETTERS[1:3],LETTERS[1:3]))
  S <- data.frame(Date=as.Date("2020-01-01"),A=1,B=1,C=1)
  w <- as.numeric(weight_by_maximum_diversification(S,covariance=C,regularization=0)[1,-1])
  ratio <- function(w) sum(w*sqrt(diag(C)))/sqrt(drop(t(w)%*%C%*%w))
  grid <- expand.grid(a=seq(0,1,.01),b=seq(0,1,.01))
  grid <- grid[grid$a+grid$b<=1,]; W <- cbind(grid$a,grid$b,1-grid$a-grid$b)
  expect_gte(ratio(w),max(apply(W,1,ratio))-1e-10)
  expect_gt(max(abs(w-(1/sqrt(diag(C)))/sum(1/sqrt(diag(C))))),.01)
})

test_that("dated estimates never borrow future covariance and sample fitting is causal", {
  skip_if_not_installed("quadprog")
  d <- as.Date("2020-01-01")+0:7
  P <- data.frame(Date=d,A=c(10,11,10,12,11,13,12,14),B=c(10,9,10,9,11,10,12,11))
  f <- forecast_covariance(P,lookback_periods=3)
  expect_equal(f$dates,d[4:8])
  expected <- cov(as.matrix(P[2:4,-1])/as.matrix(P[1:3,-1])-1)
  expect_equal(f$matrices[[1]],expected)
  changed <- P; changed[7:8,2:3] <- changed[7:8,2:3]*10
  f2 <- forecast_covariance(changed,lookback_periods=3)
  expect_equal(f$matrices[1:3],f2$matrices[1:3])
  expect_equal(f$matrices[1:3],forecast_covariance(P[1:6,],lookback_periods=3)$matrices)
  S <- P; S[,2:3] <- 1
  w <- weight_by_minimum_variance(S,covariance=f)
  expect_equal(rowSums(as.matrix(w[1:3,-1])),rep(0,3))
  expect_equal(attr(w,"allocation_diagnostics")$covariance_date[4:8],d[4:8])
  constant <- as_covariance_forecasts(f$matrices[1],f$dates[1])
  carried <- weight_by_minimum_variance(S,covariance=constant)
  expect_equal(as.numeric(carried[4,-1]),as.numeric(carried[8,-1]))
  expect_equal(length(forecast_covariance(P[1:2,],lookback_periods=3)$dates),0L)
})

test_that("monthly decisions hold actual shares and delay fills by observations", {
  d <- as.Date(c("2020-01-30","2020-01-31","2020-02-03","2020-02-04"))
  P <- data.frame(Date=d,A=c(10,12,15,20))
  W <- data.frame(Date=d,A=c(1,0,0,1))
  b <- run_backtest(P,W,initial_capital=100,rebalance="monthly")
  expect_equal(b$positions$A,c(10,10,0,0))
  expect_equal(b$portfolio_values,c(100,120,150,150))
  expect_equal(b$transactions$Date,d[c(1,3)])
  delayed <- run_backtest(P,W,initial_capital=100,rebalance="monthly",trade_delay=1)
  expect_equal(delayed$positions$A,c(0,8,8,0))
  expect_equal(delayed$transactions$Date,d[c(2,4)])
  expect_equal(delayed$transactions$DecisionDate,d[c(1,3)])
  expect_equal(delayed$portfolio_values,c(100,100,124,164))
  expect_equal(run_backtest(P,W,initial_capital=100,rebalance=d[c(1,3)])$portfolio_values,b$portfolio_values)
  expect_error(run_backtest(P,W,rebalance="moon"),"Unknown schedule")
})

test_that("cash ledger charges entry and exit costs exactly once", {
  d <- as.Date("2020-01-01")+0:1
  P <- data.frame(Date=d,A=c(100,100)); W <- data.frame(Date=d,A=c(1,0))
  b <- run_backtest(P,W,initial_capital=1000,commission_bps=10,slippage_bps=20)
  expect_equal(b$positions$A,c(9,0))
  expect_equal(b$cash,c(97.2982,994.6),tolerance=1e-10)
  expect_equal(b$portfolio_values,c(997.2982,994.6),tolerance=1e-10)
  expect_equal(b$transactions$Price,c(100.2,99.8))
  expect_equal(b$transactions$Commission,c(.9018,.8982))
  expect_equal(b$transactions$Slippage,c(1.8,1.8))
  expect_equal(sum(b$costs$Total),5.4)
  expect_equal(b$total_return,-.0054)
  expect_equal(prod(1+b$returns)-1,b$total_return)
  expect_equal(backtest_metrics(b)$max_drawdown,-.0054)
  expect_equal(b$cash,1000+cumsum(b$transactions$CashChange))
  expect_true(all(b$cash>=0))
  expect_equal(b$execution$returns_basis,"net")
})

test_that("stops charge execution costs and holdings persist after a stop", {
  d <- as.Date("2020-01-01")+0:2
  P <- data.frame(Date=d,A=c(100,80,85)); W <- data.frame(Date=d,A=rep(1,3))
  b <- run_backtest(P,W,initial_capital=1000,rebalance="monthly",
    commission_bps=10,slippage_bps=20,stop_loss=.1,stop_monitoring_prices=P)
  expect_equal(b$positions$A,c(9,0,0))
  expect_equal(b$transactions$Type,c("Rebalance","StopLoss"))
  expect_equal(b$transactions$Price,c(100.2,79.84))
  expect_equal(b$cash[3],97.2982+9*79.84*(1-.001))
  expect_equal(b$cash[3],1000+sum(b$transactions$CashChange))
  expect_equal(sum(b$costs$Total),sum(b$transactions$Commission+b$transactions$Slippage))
})

test_that("daily analytics includes initial execution costs", {
  d <- as.Date("2020-01-01")+0:99
  P <- data.frame(Date=d,A=rep(100,100)); W <- data.frame(Date=d,A=c(1,rep(0,99)))
  b <- run_backtest(P,W,initial_capital=1000,commission_bps=10,slippage_bps=20)
  D <- P; D$SPY <- 100+seq_len(100)
  a <- analyze_performance(b,D,benchmark_symbol="SPY")
  expect_equal(a$metrics$total_return,b$total_return)
  expect_equal(a$metrics$max_drawdown,-.0054)
  expect_equal(a$risk$drawdown_info$max_drawdown,-.0054)
  expect_equal(a$daily$returns,b$returns)
})
