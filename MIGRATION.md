# Updating a PortfolioTesteR strategy

## From 0.2.0 to 0.2.1

Check any call to `weight_by_rank()` where selected stocks can have
zero or negative scores. The new default, `positive_only = FALSE`,
includes them. Missing scores never qualify. Setting `ascending = TRUE`
favours the lowest eligible score. A negative score never opens a short
position.

```r
library(PortfolioTesteR)
scores <- data.frame(Date = as.Date("2024-01-05"), A = -0.08, B = -0.03, C = 0.02)
selected <- filter_top_n(scores, n = 3)
weight_by_rank(selected, scores, ascending = TRUE)
weight_by_rank(selected, scores, ascending = TRUE, positive_only = TRUE)
```

The first call gives A half the allocation, B one third and C one sixth.
The second restores the earlier eligibility rule and allocates everything
to C. If every selected score is zero or negative, the second call targets
cash. For a rank rule in `weight_by_regime()`, use
`list(method = "rank", positive_only = TRUE)` to retain that rule.
Signal-proportional weighting is unchanged.

## From 0.1.4 to 0.2.0

Start by checking the input data and the first few rows of signals, weights
and trades. Changes in any one of these can affect the final performance report.

## Use the new example data

```r
library(PortfolioTesteR)
market <- simulate_example_market(seed = 42)
prices <- market$weekly
sectors <- market$sectors
benchmark <- market$benchmark
```

The stock symbols, dates and prices have changed. Use `sample_stock_sectors`
in place of `sample_sp500_sectors`. For real prices, supply corresponding
classifications and a benchmark covering the same period.

## Choose the behaviour your strategy needs

| Decision | Default in 0.2.0 | Alternative |
| --- | --- | --- |
| Missing momentum | Exclude unavailable returns from selection | Use `na_policy = "legacy_zero"` in `calc_momentum()` to substitute zero. |
| Uninvested cash | Keep partial exposure when combining weights | Use `fully_invest = TRUE` in `combine_weights()` to invest a nonempty blend fully. |
| Monthly prices | Group observations by calendar month | Use `convert_to_nweeks(prices, n = 4)` for consecutive 28-day groups. |
| Percentile thresholds | Estimate using observations through the current date | Use `percentile_scope = "full_sample"` only for retrospective analysis. |

Each option affects its own calculation. To compare two versions, keep the
inputs fixed and record the package version and options used in each run.

## Check dates and model settings

* Give each price table a `Date` column of class `Date` in increasing order,
  with no missing or duplicate dates. Check daily and weekly data separately.
* Specify both limits when comparing models. For instance,
  `caps = list(max_per_symbol = 1, max_per_group = 0.40)` limits each group
  to 40% without imposing a tighter cap on individual stocks.
* Set `warmup_periods = is_periods` to supply the full training history to
  the test builder. Requesting more than the training length raises an error.

## Check trading and performance assumptions

* `cap_turnover()` limits changes in target weights, including cash.
  `run_backtest(max_turnover = ...)` limits scheduled trades against actual
  holdings. Stop orders are handled separately.
* Set `commission_bps` and `slippage_bps` in `run_backtest()` to charge
  costs as trades occur. Avoid charging those costs again in a separate
  performance calculation.
* The Sharpe ratio uses periodic excess returns. Use `cagr_over_volatility`
  for the ratio of compounded annual growth to annualised volatility.
  Recheck any parameter rankings that use the Sharpe ratio.
* For covariance-based maximum diversification, use
  `weight_by_maximum_diversification()`. The old `max_div` option uses
  inverse volatility.

See `news(package = "PortfolioTesteR")` for the release notes.
