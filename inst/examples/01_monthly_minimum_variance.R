library(PortfolioTesteR)
data("sample_prices_daily")
prices <- sample_prices_daily

momentum <- calc_momentum(prices, lookback = 60)
selected_assets <- filter_top_n(momentum, n = 5)
portfolio_weights <- weight_by_minimum_variance(
  selected_assets, prices, lookback_periods = 60
)

portfolio <- run_backtest(
  prices, portfolio_weights,
  rebalance = "monthly", trade_delay = 1,
  commission_bps = 5, slippage_bps = 2,
  name = "Monthly momentum / minimum variance"
)
print(portfolio)
plot(portfolio, type = "performance")
