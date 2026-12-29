# PortfolioTesteR 0.2.1

## Changed default for rank weights

* `weight_by_rank()` now ranks all selected stocks with finite scores.
  Zero and negative scores can receive positive weights. Set
  `ascending = TRUE` to give the lowest eligible score the most weight.
  This change can alter holdings, cash and trades. To use the 0.2.0
  eligibility rule, set `positive_only = TRUE` in `weight_by_rank()`
  or in a `weight_by_regime()` rule with `method = "rank"`.
* Missing scores never qualify. An empty eligible set targets cash.
  `weight_by_signal()` still allocates only to positive signals.

## Fixes and examples

* Fixed stock names such as `M`, `gross_pos` and `j` interfering with
  exposure caps, cash balances, top and bottom selection, and weighting
  by rank, signal, risk parity or hierarchical risk parity.
* Fixed `filter_by_metric()` on single dates and for a stock named
  `keep`. When `min_qualified` requires extra stocks, the filter now
  adds the closest finite values outside the threshold.
* Fixed `select_top_k_scores()` so it honours the requested tie method.
  The default still breaks ties in column order. Invalid counts and
  missing or reversed interval bounds now give clear errors.
* Fixed score transformations, score combinations and carried weights
  for stock columns whose names match internal variables, such as `v`,
  `w` or `last`. Single-date score combinations now store each stock's
  result independently.
* Added worked examples to 30 help pages, including model tuning,
  walk-forward testing and an offline setup for an optional VIX download.
* Clarified how selection, ties and ranking determine target weights.

## Performance

* `run_backtest()` now reuses the prices and weights prepared during
  validation and allocates the position columns once. Existing strategies
  use the faster backtest without changes to their code.

# PortfolioTesteR 0.2.0

## Licence change

* Version 0.2.0 changes the licence from MIT to the GNU Affero General
  Public License, version 3 only (`AGPL-3`). Earlier MIT releases remain
  available under their original terms.

## Upgrading from 0.1.4

These changes can affect holdings, returns and strategy rankings.

* The examples now use simulated prices, sectors and a separate benchmark.
  Generate all five tables with `simulate_example_market(seed = 42)`.
  Replace `sample_sp500_sectors` with `sample_stock_sectors`.
* `calc_momentum()` now returns `NA` when a return is unavailable.
  Top-N selection skips these values. Use `na_policy = "legacy_zero"`
  to restore the earlier momentum behaviour.
* `combine_weights()` now preserves uninvested cash. Set
  `fully_invest = TRUE` to scale a nonempty blend to 100%.
* Monthly price conversions now follow calendar months. For fixed
  four-week groups, use `convert_to_nweeks(prices, n = 4)`.
* `cap_turnover()` and `turnover_by_date()` now include cash. Starting
  entirely in cash, a target turnover limit of 0.20 allows an initial
  investment of up to 20%.
* `backtest_metrics()` and `metric_sharpe()` now use the same annualised
  Sharpe ratio based on periodic excess returns. The separate
  `cagr_over_volatility` measure uses compound annual growth.

## New features

* `run_backtest()` can value a portfolio daily and rebalance monthly,
  holding shares between trades. You can delay orders, limit turnover,
  charge commission and slippage on trades, and earn interest on cash.
* Pass prices to `forecast_covariance()` to estimate covariance from
  historical returns or fit a DCC or GO-GARCH model with `rmgarch`.
  Allocate with `weight_by_minimum_variance()`
  or `weight_by_maximum_diversification()`. The older `max_div` option
  still uses inverse volatility.
* `backtest_metrics()` adds rolling statistics, daily monitoring and
  benchmark comparisons. Use `run_backtest(..., metrics = TRUE)` to
  store the expanded report with the portfolio.
* Create, update and query a local SQLite price database with
  `create_market_database()`, `update_market_database()` and
  `load_market_prices()`.
* Parameter grids and walk-forward training searches can use multiple
  local workers.

## Corrections

* Momentum, rolling volatility and lagged features now reject out-of-order,
  duplicate or missing dates before calculating signals.
* Grouped models now match predictions by group name even when factor
  levels are in a different order.
* `tune_ml_backtest()` applies the selected parameter in a one-column grid.
  `wf_sweep_tabular()` keeps the stock count limit with each ranked result
  when `max_per_group` is in the grid.
* `run_walk_forward()` accepts the entire training window as warmup and
  reports an error if more rows are requested.
* `apply_regime()` preserves fractional exposure for logical and integer
  selections. Percentile thresholds now use expanding history by default.
* Rolling model fits exclude training labels whose outcomes fall after
  the fitting date.
* Walk-forward returns include each window's initial trading charge.
  `pt_collect_results()` now uses executed trades by default for cost
  estimates.
* Automatic price requests through `sql_adapter()` respect the requested
  date range. `download_sp500_sectors()` returns current classifications
  and stops if it cannot match every requested stock.

# PortfolioTesteR 0.1.4

## New
- `ml_backtest_multi()` — run ML backtests across multiple horizons/schedules.
- `pt_collect_results()` — one-call collector for coverage, IC (raw & OOS-only), turnover, perf tables, and cost sweeps.
- `scores_oos_only()` — keep scores only on OOS decision dates.

## Improvements
- Vignettes stabilized on knitr/rmarkdown (no Quarto dependency during checks).
- Expanded `R/globals.R` to silence data.table NSE NOTES.
- Regenerated docs with UTF-8 to avoid Non-ASCII warnings.

## Compatibility
- No breaking API changes.
