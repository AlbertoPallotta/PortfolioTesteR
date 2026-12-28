library(PortfolioTesteR)
data("sample_prices_daily")
daily_prices <- sample_prices_daily

# A monthly price table for inspection. Keep daily prices for the backtest.
monthly_prices <- convert_to_monthly(daily_prices, method = "last")
print(head(monthly_prices[, c("Date", "SIM01"), with = FALSE]))

momentum <- calc_momentum(daily_prices, lookback = 60)
leaders <- filter_top_n(momentum, n = 5)
portfolio_weights <- weight_equally(leaders)

portfolio <- run_backtest(
  daily_prices, portfolio_weights,
  rebalance = "monthly", trade_delay = 1,
  cash_rate = 0.04, commission_bps = 5, slippage_bps = 2,
  metrics = TRUE
)
print(portfolio)

# Add a reference asset and a risk-free rate without simulating trades again.
data(sample_benchmark)
report <- backtest_metrics(portfolio, benchmark = sample_benchmark, risk_free_rate = 0.03)
print(report[c("sharpe_ratio", "information_ratio", "tracking_error")])

trend <- rolling_performance(portfolio, window = 126)
plot(trend)
