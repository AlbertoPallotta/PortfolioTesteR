test_that("a daily report marks weekly positions and agrees with actual daily valuation", {
  d <- as.Date("2025-01-03")+0:84
  d <- d[as.POSIXlt(d)$wday %in% 1:5]
  fri <- as.POSIXlt(d)$wday==5
  p <- data.frame(Date=d,A=100)
  p$A[13] <- 80
  monitor <- p
  monitor$Index <- 100+sin(seq_along(d))
  w <- data.frame(Date=d,A=as.numeric(seq_along(d)>1))
  b <- run_backtest(p[fri,],w[fri,],initial_capital=1000,
                    metrics=list(periods_per_year=52,risk_free_rate=.02,target_return=.01))
  daily <- run_backtest(p,w,initial_capital=1000,rebalance=d[fri])
  direct <- backtest_metrics(daily,periods_per_year=252,risk_free_rate=.02,
                             target_return=.01,benchmark=monitor$Index)
  before <- data.table::copy(b)
  input <- data.table::as.data.table(monitor)
  expect_silent(m <- backtest_metrics(b,daily_prices=input,benchmark="Index"))
  expect_equal(b,before)
  expect_equal(as.data.frame(input),monitor)
  expect_equal(b$metrics$max_drawdown,0)
  expect_equal(m$max_drawdown,-.2)
  expect_equal(m$annualisation$periods_per_year,252)
  expect_equal(m$annualisation$start,b$first_trade_date)
  expect_equal(m$annualisation$frequency_source,"daily monitoring default (252)")
  expect_equal(m$analysis$daily$values,daily$portfolio_values)
  expect_equal(m$analysis$daily$benchmark_returns,c(0,diff(monitor$Index)/head(monitor$Index,-1)))
  expect_equal(m$analysis$benchmark$information_ratio,m$information_ratio)
  expect_equal(m$analysis$benchmark$tracking_error,m$tracking_error)
  expect_equal(m$executed_turnover,b$metrics$executed_turnover)
  expect_equal(m$annual_purchase_turnover,b$metrics$annual_purchase_turnover)
  for (k in c("max_drawdown","volatility","sharpe_ratio","total_return","information_ratio",
              "downside_capture","tracking_error","annualized_return","sortino_ratio","warmup_periods"))
    expect_equal(m[[k]],direct[[k]])
  expect_equal(m$analysis,analyze_performance(b,input,benchmark_symbol="Index"))
  expect_null(backtest_metrics(b,daily_prices=monitor)$analysis$benchmark)
  custom <- backtest_metrics(b,periods_per_year=260,daily_prices=monitor,period="full",
                             benchmark=monitor[c("Date","Index")],confidence_level=.98)
  expect_equal(custom$annualisation$periods_per_year,260)
  expect_equal(custom$annualisation$start,d[1])
  expect_equal(custom$confidence_level,.98)
  expect_equal(custom$analysis$benchmark$tracking_error,custom$tracking_error)
  expect_error(backtest_metrics(b,daily_prices=monitor[-6,]),"valuation date")
  expect_error(backtest_metrics(b,daily_prices=transform(monitor,A=A+1)),"agree")
  expect_error(backtest_metrics(b,daily_prices=transform(monitor,A=NA_real_)),"positive")
  expect_error(backtest_metrics(b,daily_prices=monitor[c(1,1:61),]),"unique")
  expect_error(backtest_metrics(b,daily_prices=monitor,benchmark="Missing"),"benchmark")
  expect_error(run_backtest(p,w,metrics=list(daily_prices=monitor)),"after the backtest")
})

test_that("cash, entry costs and interim trades cannot be lost on a changed grid", {
  d <- as.Date("2025-01-01")+0:29
  p <- data.frame(Date=d,A=c(100,80,rep(100,28)))
  w <- data.frame(Date=d,A=.5)
  b <- run_backtest(p,w,rebalance="monthly",cash_rate=.04,commission_bps=5)
  report <- backtest_metrics(b,daily_prices=p)
  expect_equal(report[names(backtest_metrics(b))],backtest_metrics(b))
  expect_equal(report$analysis$daily$returns,b$returns)
  expect_equal(report$analysis$daily$values,b$portfolio_values)
  ix <- seq(1,29,by=7)
  weekly <- run_backtest(p[ix,],w[ix,],cash_rate=.04)
  expect_error(backtest_metrics(weekly,daily_prices=p),"cash interest")
  stopped <- run_backtest(p[ix,],w[ix,],stop_loss=.1,stop_monitoring_prices=p)
  expect_error(backtest_metrics(stopped,daily_prices=p),"trades between")
  one <- run_backtest(p[1,,drop=FALSE],w[1,,drop=FALSE])
  expect_true(is.na(backtest_metrics(one,daily_prices=p)$sharpe_ratio))
})
