library(PortfolioTesteR)
data("sample_prices_daily")
prices <- sample_prices_daily

momentum <- calc_momentum(prices, lookback = 60)
selected_assets <- filter_top_n(momentum, n = 5)
portfolio_weights <- weight_by_maximum_diversification(
  selected_assets, prices, lookback_periods = 60, max_per_symbol = 0.4
)

portfolio <- run_backtest(
  prices, portfolio_weights,
  rebalance = "monthly", trade_delay = 1,
  commission_bps = 5, slippage_bps = 2,
  name = "Monthly momentum / maximum diversification"
)
print(portfolio)
plot(portfolio, type = "performance")
