# example_risk_parity.R
# =====================
# Demonstrates defensive portfolio construction using volatility weighting.
# Lower volatility stocks receive higher allocations.

library(PortfolioTesteR)

# Load sample data
data("sample_prices_weekly")
prices <- sample_prices_weekly

# Calculate momentum for stock selection
momentum <- calc_momentum(prices, lookback = 12)

# Select top 15 stocks by momentum
selected <- filter_top_n(momentum, n = 15)

# Weight inversely by volatility (defensive approach)
# The weighting function estimates volatility from the previous 20 price rows.
weights <- weight_by_risk_parity(
  selected_df = selected, prices_df = prices,
  method = "inverse_vol", lookback_periods = 20, min_periods = 20
)

# Run backtest
result <- run_backtest(
  prices = prices,
  weights = weights,
  initial_capital = 100000,
  name = "Defensive Momentum"
)

print(result)
