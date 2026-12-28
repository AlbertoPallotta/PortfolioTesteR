test_that("target turnover preserves cash, partial exposure and input identity", {
  d <- as.Date("2024-01-01")+0:6
  w <- data.frame(Date=d,A=c(0,.4,.8,.3,.5,0,0),B=c(0,0,0,.7,.5,0,.2))
  expect_equal(turnover_by_date(w)$turnover,c(0,.4,.4,.7,.2,1,.2))
  z <- data.table::data.table(Date=d,A=c(1L,1L,1L,1L,1L,0L,0L),B=0L)
  original <- data.table::copy(z)
  capped <- cap_turnover(z,.2)
  expect_equal(capped$A,c(.2,.4,.6,.8,1,.8,.6))
  expect_equal(turnover_by_date(capped)$turnover,rep(.2,7))
  expect_equal(original,z)
  expect_type(capped$A,"double")
  expect_equal(cap_turnover(w,1)$A,w$A)
  expect_equal(cap_turnover(w,0)$B,rep(0,7))
  expect_error(turnover_by_date(transform(w, A=2)),"Target weights")
  expect_error(cap_turnover(w[c(1,1),]),"unique")
  expect_error(turnover_by_date(transform(w, A=NA_real_)),"finite")
})

test_that("scheduled limit covers entry, switches, drift, partial exits and zero", {
  d <- as.Date("2023-01-01")+0:10
  p <- data.frame(Date=d,A=10,B=10)
  w <- data.frame(Date=d,A=c(rep(1,5),rep(0,6)),B=c(rep(0,5),rep(1,3),rep(0,3)))
  b <- run_backtest(p,w,initial_capital=1000,max_turnover=.20)
  t <- b$rebalance_turnover
  expect_equal(b$positions$A,c(20,40,60,80,100,80,60,40,32,24,16))
  expect_equal(b$positions$B,c(0,0,0,0,0,20,40,60,48,36,24))
  expect_equal(t$BuyValue,c(rep(200,8),0,0,0))
  expect_equal(t$SellValue,c(rep(0,5),rep(200,6)))
  expect_equal(t$Turnover,rep(.2,11))
  expect_equal(t$Requested[c(1,5,6,9)],c(1,.2,1,1))
  expect_equal(b$cash[11],600)
  expect_equal(b$execution$max_turnover,.20)
  expect_true(any(grepl("Scheduled reallocation limit",capture.output(print(b)))))
  expect_equal(backtest_metrics(b)$executed_turnover,2.8)
  off <- run_backtest(p,w,max_turnover=0)
  expect_equal(off$n_transactions,0)
  expect_true(all(off$rebalance_turnover$Turnover==0))
  expect_equal(off$cash,rep(100000,11))
  unrestricted <- run_backtest(p,w,initial_capital=1000)
  expect_equal(run_backtest(p,w,initial_capital=1000,max_turnover=1)$transactions,
               unrestricted$transactions)
  expect_null(unrestricted$execution$max_turnover)
  expect_equal(unrestricted$rebalance_turnover$Turnover,turnover_by_date(w)$turnover)
  for (bad in list(NA_real_,TRUE,Inf,1.2,-1,c(0,1),"0.1"))
    expect_error(run_backtest(p,w,max_turnover=bad),"max_turnover")
  p$A[6:11] <- 12
  p$B[6:11] <- 8
  balanced <- data.frame(Date=d,A=.5,B=.5)
  drift <- run_backtest(p,balanced,initial_capital=2400,max_turnover=.20)
  expect_equal(drift$rebalance_turnover$Turnover[6],.10)
  expect_equal(turnover_by_date(balanced)$turnover[6],0)
})

test_that("delay, whole shares and optional costs are reflected in actual turnover", {
  d <- as.Date(c("2025-01-02","2025-01-03","2025-01-10","2025-02-03","2025-02-04"))
  p <- data.frame(Date=d,A=c(1,20,20,20,40),B=60)
  w <- data.frame(Date=d,A=c(1,0,0,0,1),B=c(0,1,1,1,0))
  b <- run_backtest(p,w,initial_capital=1000,rebalance="monthly",trade_delay=1,
    commission_bps=15,slippage_bps=10,cash_rate=.03,max_turnover=.2)
  t <- b$rebalance_turnover
  expect_equal(t$Date,d[c(2,5)])
  expect_equal(t$DecisionDate,d[c(1,4)])
  expect_equal(t$PreTradeEquity[1],1000*1.03^(1/365.25))
  expect_equal(t$BuyValue[1],200)
  expect_equal(b$cash[2],t$PreTradeEquity[1]-200*1.001*1.0015)
  expect_equal(b$positions$A[2:4],rep(10,3))
  expect_true(all(t$Turnover<=.2+1e-12))
  expect_equal(b$cash[5],1000+sum(b$cash_interest)+sum(b$transactions$CashChange))
  expect_true(all(b$cash>=-1e-9))
  small <- run_backtest(p,w,initial_capital=50,rebalance="monthly",trade_delay=1,max_turnover=.2)
  expect_equal(small$n_transactions,0)
  expect_equal(small$rebalance_turnover$Turnover,c(0,0))
  # The first asset costs 20, above the 10 allowance. The second costs 60,
  # above total equity of 50, so there is no whole-share order to limit.
  expect_equal(small$rebalance_turnover$Requested,c(.8,0))
  expect_equal(small$rebalance_turnover$Limited,c(TRUE,FALSE))
  missing <- run_backtest(p,w,trade_delay=5,max_turnover=.2)
  expect_equal(nrow(missing$rebalance_turnover),0L)
})

test_that("stop sales remain unrestricted and distinct from scheduled trades", {
  d <- as.Date("2024-01-01")+0:6
  p <- data.frame(Date=d,A=c(rep(10,5),8,8))
  w <- data.frame(Date=d,A=1)
  b <- run_backtest(p,w,initial_capital=1000,max_turnover=.2,
                    stop_loss=.1,stop_monitoring_prices=p)
  expect_equal(b$transactions$Shares[b$transactions$Type=="StopLoss"],-100)
  expect_equal(b$rebalance_turnover$Turnover[6],0)
  expect_equal(b$positions$A[6],0)
  expect_equal(b$cash[6],800)
  expect_equal(b$positions$A[7],20)
  expect_equal(b$rebalance_turnover$Turnover[7],.2)
})

test_that("limited rebalances reconcile with actual holdings and both sides of the ledger", {
  set.seed(5)
  d <- as.Date("2025-01-01")+0:49
  p <- data.frame(Date=d,A=runif(50,38,55),B=runif(50,21,32),C=runif(50,47,93))
  w <- data.frame(Date=d,A=rep(c(.68,0,.1,0,0),10),
                  B=rep(c(.25,.15,.3,1,0),10),C=rep(c(.07,.8,.15,0,0),10))
  b <- run_backtest(p,w,initial_capital=2000,commission_bps=22,slippage_bps=31,
                    cash_rate=.03,max_turnover=.17,trade_delay=1)
  t <- b$rebalance_turnover
  holdings <- as.matrix(as.data.frame(b$positions)[-1L])
  prices <- as.matrix(p[-1L])
  moves <- (holdings[-1L,]-holdings[-50L,])*prices[-1L,]
  equity <- rowSums(holdings[-50L,]*prices[-1L,])+b$cash[-50]+b$cash_interest[-1]
  # Cash as a fourth position makes half the full absolute change one-way.
  cash_move <- -rowSums(moves)
  independent <- (rowSums(abs(moves))+abs(cash_move))/(2*equity)
  expect_equal(t$PreTradeEquity,equity,ignore_attr=TRUE)
  expect_equal(t$Turnover,independent,ignore_attr=TRUE)
  expect_true(all(independent<=.17+1e-12))
  expect_true(all(b$cash>=-1e-8))
  expect_true(any(t$BuyValue>0 & t$SellValue>0))
  tx <- b$transactions
  expect_equal(sum(t$BuyValue+t$SellValue),sum(abs(tx$Shares)*tx$QuotePrice))
  expect_equal(sum(tx$Commission),sum(abs(tx$Value))*.0022)
  expect_equal(sum(tx$Slippage),sum(t$BuyValue+t$SellValue)*.0031)
  expect_equal(tail(b$cash,1),2000+sum(tx$CashChange)+sum(b$cash_interest))
})
