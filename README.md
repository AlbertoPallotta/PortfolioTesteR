<h1 align="center">PortfolioTesteR</h1>

<p align="center"><img src="man/figures/logo.png" alt="PortfolioTesteR logo" width="600"></p>

## Test Investment Strategies with English-Like Code

PortfolioTesteR is an open-source R package for exploring investment strategies
with clear, readable code. Choose your data, calculate signals, select assets,
assign weights and inspect the resulting portfolio.

It is designed for students, individual investors and researchers who want to
develop ideas step by step, using functions such as `filter_top_n()`,
`weight_equally()` and `run_backtest()`.

## Why PortfolioTesteR?

- 📝 **Readable strategy steps:** function names describe the choices you make.
- 🎓 **Built for exploration:** examine prices, signals, selections and weights
  as ordinary R tables.
- 🧩 **Combine your own rules:** connect indicators, filters and allocation methods
  to express a portfolio strategy.
- 📊 **Inspect performance:** view trades, residual cash, equity and performance
  summaries, with their calculation assumptions documented below.
- 🚀 **Start with included data:** try the weekly momentum example without
  downloading a dataset.
- 💻 **Free and open source:** use and adapt the package under the GNU AGPL version 3.

## Installation

This guide describes **0.2.1**. Check your installed version before using
the updated examples. When installing from a local source archive, use
the path to the archive on your computer.

```r
install.packages("PortfolioTesteR_0.2.1.tar.gz", repos = NULL, type = "source")
library(PortfolioTesteR)
packageVersion("PortfolioTesteR")
```

Install the Imports listed in DESCRIPTION beforehand. Optional ML engines stay
optional. See [NEWS](https://github.com/AlbertoPallotta/PortfolioTesteR/blob/v0.2.1/NEWS.md) for changes from 0.1.4.

## Get prices and sectors

### Yahoo Finance and a local SQLite database

Use the optional online requests only with permission for automated access,
storage and reuse. Check [Yahoo's terms](https://legal.yahoo.com/xw/en/yahoo/terms/otos/index.html).
The package ships simulated data. The following code runs on your computer.

```r
# Once, if needed, install.packages(c("quantmod", "rvest", "RSQLite"))
symbols <- c("AAPL", "MSFT", "NVDA")
prices <- yahoo_adapter(
  symbols = symbols,
  start_date = "2020-01-01",
  end_date = "2025-01-01",
  frequency = "daily"
)
setdiff(symbols, names(prices))
colSums(is.na(prices))
```

Inspect the returned symbols and gaps first. Yahoo prices use Close via
`quantmod`. The end date is exclusive. A failed request can omit a stock.
Use `csv_adapter()` or `manual_adapter()` for prices you already hold.

```r
# Create once in your chosen working directory.
create_market_database("market.sqlite", prices)

# Later sessions can work offline.
prices <- load_market_prices("market.sqlite")
weekly_prices <- load_market_prices("market.sqlite", frequency = "weekly")
```

For additional authorised observations, use a separate request and append
the new dates. Overlapping records keep their original price.

```r
more_prices <- yahoo_adapter(symbols, "2025-01-01", "2025-04-01")
update_market_database("market.sqlite", more_prices)
prices <- load_market_prices("market.sqlite")
```

For sector strategies, request the actual downloaded symbols. A missing
match stops the lookup and identifies the ticker. You can supply your own
verified table with `Symbol` and `Sector` columns for other markets.

```r
sectors <- download_sp500_sectors(prices = prices)
head(sectors)
```

This optional lookup uses the [current Wikipedia constituents table](https://en.wikipedia.org/wiki/List_of_S%26P_500_companies).
It includes a source and retrieval date. Applying today's sectors and
members to earlier years can introduce survivorship and look-ahead bias.
Use point-in-time records for historical work. See the installed
`vignette("market-data", package = "PortfolioTesteR")` for the SQL date
conventions and local examples.

### Start offline

One call gives you the same 20 fictional stocks on three calendars. Weekly
and monthly closes come from the daily prices. Use a different seed to try
a different market.

```r
market <- simulate_example_market(seed = 42)

prices <- market$daily
weekly_prices <- market$weekly
monthly_prices <- market$monthly
sectors <- market$sectors
benchmark <- market$benchmark
```

The benchmark tracks an equal initial investment in all 20 stocks, held
without rebalancing. It stays separate from the stocks you can select.
Try ranking stocks within their own sectors.

```r
momentum <- calc_momentum(weekly_prices, lookback = 12)
sector_ranks <- rank_within_sector(momentum, sectors)
tail(sector_ranks, 3)
```

## Quick Start Example

```r
library(PortfolioTesteR)

# Load sample data
data(sample_prices_weekly)

# Calculate 12-week momentum
momentum <- calc_momentum(sample_prices_weekly, lookback = 12)

# Select top 10 momentum stocks
top_momentum <- filter_top_n(momentum, n = 10)

# Weight selected stocks equally
weights <- weight_equally(top_momentum)

# Run backtest
result <- run_backtest(
  prices = sample_prices_weekly,
  weights = weights,
  initial_capital = 100000,
  name = "Simple Momentum"
)

# View results
print(result)
summary(result)
plot(result)
```

The default `na_policy="propagate"` leaves the first 12 momentum observations
unavailable, so Top-N waits for defined signals. Targets and prices still use
the same row: the example assumes a decision at the observed close can be
executed at that close. Lag signals or weights when your execution convention
requires it; this version does not add an automatic trading delay.

## New readable allocation and execution tools (0.2.0)

This version adds minimum-variance and maximum-diversification
optimisers, optional DCC/GO-GARCH covariance forecasts, separate rebalancing and
daily valuation, and execution costs deducted from cash. The earlier examples
below retain their original settings; calls without cost arguments remain gross.

```r
library(PortfolioTesteR)
data("sample_prices_daily")
prices <- sample_prices_daily
momentum <- calc_momentum(prices, lookback = 60)
selected_assets <- filter_top_n(momentum, n = 5)
portfolio_weights <- weight_by_minimum_variance(
  selected_assets, prices, lookback_periods = 60
)
portfolio <- run_backtest(
  prices, portfolio_weights, rebalance = "monthly", trade_delay = 1,
  commission_bps = 5, slippage_bps = 2
)
plot(portfolio, type = "performance")
```

Install optional `quadprog` for these optimisers. Replace the weighting function
with `weight_by_maximum_diversification()` to maximise the diversification ratio;
the older `max_div` alias is inverse-volatility weighting, not this optimiser.
Both optimisers support final asset caps and an explicit small diagonal ridge.
An impossible full allocation raises an error rather than silently relaxing caps.

For conditional covariance, use `covariance_forecasts <- forecast_covariance(...)`
with a `rmgarch::dccspec()` or `rmgarch::gogarchspec()` model, then pass
`covariance = covariance_forecasts` to either optimiser. Model options and actual
fit dates remain inspectable. `refit_every`, `forecast_every` and `rebalance` are
separate choices. Integration requires optional `rmgarch` and `xts`; examples
construct marginal specifications with `rugarch`. Other models need verified,
dated matrices passed through `as_covariance_forecasts()`; automatic support for
every multivariate GARCH family is not claimed.

The source package includes optional DCC/GO-GARCH integration tests in
`tests/testthat/test-mgarch-causality.R`. When `rmgarch`, `rugarch` and `xts`
are installed, they fit a small bundled-price panel and check that truncating
or changing future observations leaves earlier forecasts unchanged. They also
check fit cutoffs and forecast updates between refits. Missing dependencies
produce explicit skips; these tests do not download data or substitute a model.

Calendar decisions use the first available observation of the period. A forecast
dated t uses information through t's close and estimates the following observed
return's covariance. Monthly trading does not turn that into a monthly-horizon
forecast. `trade_delay = 1` fills a decision at the next supplied close. Between
trades the engine retains shares, rather than resetting portfolio weights daily.

Commission is a percentage of executed notional; slippage changes the fill price
adversely. Both affect available cash immediately. Purchases use whole shares in
asset-column order and may fall short of targets because of costs and rounding.
There is no liquidity or market-impact model. Cash earns zero by default. The cost ledger
and transactions distinguish commission, slippage, quotes and actual fills.
Do not add another positive `pt_collect_results()` cost to an already net result.

## Main Functions

### Data Loading
- `simulate_example_market()` - Generate daily, weekly and monthly prices, sectors and a benchmark together
- `download_sp500_sectors()` - Request current classifications for all members or a selection
- `convert_to_monthly()` - Choose monthly observations or aggregate dated numeric series
- `create_market_database()`, `update_market_database()` and `load_market_prices()` work offline with SQLite.
- `sql_adapter()` can request prices online by default. Set `auto_update = FALSE` to use only stored prices.
- `csv_adapter()` - Import a local long-format file such as Date, Symbol, Price
- `manual_adapter()` - Prepare a wide table with dates and numeric series
- `yahoo_adapter()` - Request Close prices via quantmod when authorised for automated access. See `?yahoo_adapter` for usage limits and missing symbols.
- `load_mixed_symbols()` - Combine different data sources

### Technical Indicators
- `calc_momentum()` - Price momentum
- `calc_rsi()` - Relative Strength Index
- `calc_moving_average()` - Simple moving averages
- `calc_stochastic_d()` - Stochastic oscillator
- `calc_rolling_volatility()` - Rolling historical volatility (std / range / MAD / abs-return)
- `calc_distance()` - Distance between price series

### Stock Selection
- `filter_top_n()` - Select top/bottom N stocks
- `filter_above()` - Select above threshold
- `filter_below()` - Select below threshold
- `filter_between()` - Select within range
- `combine_filters()` - Combine multiple conditions
- `apply_regime()` - Filter based on market conditions

### Portfolio Weighting
- `weight_equally()` - Equal weight (1/N)
- `weight_by_signal()` - Allocate in proportion to strictly positive signals
- `weight_by_rank()` - Rank selected stocks with finite scores, including zero and negative scores
- `weight_by_volatility()` - Price-input volatility weighting: rank (default), equal or inverse variance; not reciprocal-volatility weighting
- `weight_by_hrp()` - Hierarchical Risk Parity
- `switch_weights()` - Choose or blend two portfolios with matching dates and asset columns
- `cap_turnover()` - Limit changes between consecutive target portfolios
- `turnover_by_date()` - Measure target changes including moves to and from cash

### Backtesting & Analysis
- `run_backtest()` - Execute strategy backtest
- `backtest_metrics()` - Report on the valuation dates or supply `daily_prices` for daily monitoring
- `rolling_performance()` - Follow performance over trailing windows
- `print()` - Display backtest results
- `summary()` - Show detailed statistics
- `plot()` - Visualize performance

## Sample data included

These five objects match `simulate_example_market(seed = 42)`. Load one
directly, for example with `data(sample_stock_sectors)`.

| Object | Contents |
| --- | --- |
| `sample_prices_daily` | 1,305 simulated weekdays, 2018 through 2022 |
| `sample_prices_weekly` | 261 Friday closes |
| `sample_prices_monthly` | 60 last-weekday closes |
| `sample_stock_sectors` | SIM01 to SIM20 in four fictional sectors |
| `sample_benchmark` | Daily buy-and-hold index, Date and SimIndex |

The calendar includes holidays. The examples demonstrate the software.
Their results have no historical investment interpretation.

## Documentation

```r
vignette("getting-started", package = "PortfolioTesteR")
vignette("market-data", package = "PortfolioTesteR")
vignette("portfolio-construction", package = "PortfolioTesteR")
vignette("Getting_Started_Advanced", package = "PortfolioTesteR")
vignette("optimization-walkforward", package = "PortfolioTesteR")
list_examples()
run_example("05_monthly_cash_and_metrics.R")
```

Use the function help pages for interface documentation; selected topics also include examples. Prices, signals, selections and weights use a `Date` column and instrument columns; check each function's help for its input and alignment rules. Start with [run_backtest](https://github.com/AlbertoPallotta/PortfolioTesteR/blob/v0.2.1/man/run_backtest.Rd), [calc_momentum](https://github.com/AlbertoPallotta/PortfolioTesteR/blob/v0.2.1/man/calc_momentum.Rd) and [filter_top_n](https://github.com/AlbertoPallotta/PortfolioTesteR/blob/v0.2.1/man/filter_top_n.Rd):

```r
?run_backtest
?calc_momentum
?filter_top_n
```

## Disclaimer

This package is for educational and research purposes only. Past performance does not guarantee future results. Always conduct your own research before making investment decisions. The author is not responsible for any financial losses incurred from using this software.

## Author

Alberto Pallotta

## License

Copyright (c) 2025-2026 Alberto Pallotta.

PortfolioTesteR 0.2.1 is licensed under the
[GNU Affero General Public License, version 3 only](https://cran.r-project.org/web/licenses/AGPL-3)
(`AGPL-3.0-only`).

Commercial use is permitted. If you distribute a modified version, you must
license the covered work under the AGPL and make the corresponding source
available to recipients. If users interact with your modified version over
a network, you must prominently offer them its corresponding source at no
charge, as described in section 13.

You can read the full licence in R with
`file.show(file.path(R.home("share"), "licenses", "AGPL-3"))`.

## Contributing

We welcome contributions! Please feel free to submit issues and pull requests on [GitHub](https://github.com/AlbertoPallotta/PortfolioTesteR).

## Implementation scope

The package's educational accessibility is a design aim; reduced cognitive load or
superiority over other tools has not been established by controlled user studies.

The table summarises the capabilities supplied by this version and their principal assumptions. An implemented interface does not establish economic validity for every dataset or strategy.

| Method or capability | Implementation | Boundary |
| --- | --- | --- |
| Price adapters and indicators | Implemented | Operate on supplied prices; adjustment provenance and universe history remain input requirements. |
| Ranking, filtering and top-N selection | Implemented | Sector/group operations use caller-supplied mappings. |
| Sector-relative indicators and market/sector breadth | Implemented | `calc_sector_relative_indicators()`, `rank_within_sector()`, `calc_market_breadth()` and `calc_sector_breadth()` use supplied classifications and observations; they do not reconstruct historical sector membership. |
| Equal, signal, rank and inverse-volatility weights | Implemented | Each method has its own input and normalisation rules. |
| Portfolio volatility targeting | Implemented as a weight transformation | `vol_target()` scales weights using estimated portfolio volatility; its default down-only mode adds CASH. This does not add borrowing or margin accounting to the engine. |
| Hierarchical risk parity | Implemented with assumptions | Clustering and recursive allocation depend on the covariance sample and lookback. |
| Equal risk contribution | Long-only solver with checks | Requires positive-definite covariance and verified equal risk contributions; calculation failures warn and use equal weights. |
| Maximum diversification | Long-only covariance optimiser | `weight_by_maximum_diversification()` maximises the diversification ratio with final caps. The deprecated `max_div` alias remains inverse volatility. |
| Minimum-variance optimisation | Long-only covariance optimiser | `weight_by_minimum_variance()` uses optional quadprog with final asset caps and an explicit diagonal ridge. |
| Multivariate GARCH covariance forecasts | Optional rmgarch DCC and GO-GARCH adapters | Rolling estimates respect declared availability; other forecast sources require a verified dated adapter. |
| Position and exposure caps | Final symbol/group bounds enforced | Bounds are reapplied after normalisation; unused exposure remains cash. This is not a full-investment constraint optimiser. |
| Binary regime filtering | Implemented | Regime dates must align with the selection panel. |
| Multiple-regime classification and weighting | Implemented | `create_regime_buckets()` creates regime labels and `weight_by_regime()` selects configured weighting rules; callers must align regimes with selection rows. |
| Fractional regime exposure | Preserved by weighting functions | Apply the regime after selection filters; a common fractional row scales final asset weights, leaving residual cash. |
| Portfolio execution and cash | Implemented for the intended long-only workflow | Whole-share trades and residual cash; invalid dates, nonpositive/nonfinite prices, negative/nonfinite weights and asset sums above one are rejected. |
| Cash interest | Optional | An annual effective rate or a dated rate table accrues on the actual cash balance. The default rate is zero. |
| Borrowing, margin and complete short-sale accounting | Not implemented | Signed-weight utilities do not establish short-sale accounting. |
| Integrated commission and slippage | Optional cash-ledger execution costs | Proportional fees and adverse fill prices; zero by default. Market impact and liquidity constraints are not supplied. |
| Independent portfolio holding calendar | Implemented in `run_backtest()` | Calendar or explicit-date decisions; actual shares held between trades; separate observation-based execution delay. |
| Scheduled reallocation limit | Optional | `run_backtest(max_turnover = 0.20)` limits one-way reallocation at each scheduled execution, including initial entry and moves to cash. Separate stop orders remain unrestricted. |
| Turnover-based cost summaries | Separate post-processing | The collector defaults to executed bought plus sold notional. `portfolio_returns()` charges fractional drift-adjusted trading, including cash transitions. Neither charges engine cash before purchases. |
| Portfolio performance and benchmark-relative analytics | Implemented with assumptions | Sharpe, Sortino, drawdown and benchmark-relative summaries depend on the supplied return series, evaluation period, annualisation and benchmark alignment. |
| Multiple-testing corrections | Not implemented | White Reality Check, SPA and Deflated Sharpe Ratio corrections are not built in; parameter search does not provide them. |
| Parameter grids and walk-forward evaluation | Implemented with assumptions | Overlapping windows require an explicit interpretation; performance-decay modelling is not implemented. |
| Tabular ML | Fit-cutoff label availability enforced; optional backends | Linear uses base R; ridge, RF and XGBoost require their respective optional packages. |
| Sequence ML | Optional implementation | GRU/LSTM/CNN require a usable Keras backend. Otherwise the factory announces linear fallback and exposes the actual type. |
| Cross-sectional rank information coefficient | Implemented | `ml_ic_series_on_scores()` defaults to Spearman correlation on supplied score/label rows; the caller must restrict evaluation to the intended formation/OOS dates. |
| Independent ML portfolio holding calendar | Not supplied by the ML wrapper | Predictions on each input row become allocation opportunities; forecast horizon and refit step are different choices. |
| Historical index membership and delisting-return service | Not implemented | Universe membership, classification history and delisting treatment require external data/policies. |
| Unified regime overlay and performance-decay extensions | Future research | These were identified as optional extensions, not implemented capabilities. |

## Rank weights in 0.2.1

Select the three lowest scores, then give the lowest the greatest weight.
The first `ascending = TRUE` chooses the stocks. The second determines
which of them gets the largest allocation.

```r
scores <- data.frame(Date = as.Date("2024-01-05"),
                     A = -0.08, B = -0.03, C = 0.02, D = 0.06)
selected <- filter_top_n(scores, n = 3, ascending = TRUE)
weights <- weight_by_rank(selected, scores, ascending = TRUE)
weights
```

A receives half the allocation, B one third and C one sixth. D was
excluded at selection. Negative scores still lead to long positions.

**Upgrading from 0.2.0** can change your holdings. To keep the earlier
positive-score rule, add `positive_only = TRUE` to `weight_by_rank()`
or to the rank rule in `weight_by_regime()`. In this example, only C
would receive weight. See [the migration guide](https://github.com/AlbertoPallotta/PortfolioTesteR/blob/v0.2.1/MIGRATION.md).

## Moving an existing strategy to 0.2.0

- `combine_weights()` keeps cash by default. To reinvest a nonempty blend
  fully, use `fully_invest = TRUE`.
- `vol_target()` requires prices covering every decision date and weighted
  stock. Earlier price history is allowed. Use matching dates when combining
  filters, rankings or regimes. Regime rules are selected by name.
- `create_regime_buckets(use_percentiles = TRUE)` computes its thresholds
  from observations through the current date. Reserve
  `percentile_scope = "full_sample"` for retrospective descriptions.
- The GO-GARCH example requests FastICA stabilization. A reported failure
  to converge stops that fit, even if the backend returns matrices.
- The bundled stock series are simulated. Replace the former S&P 500
  sector sample with `sample_stock_sectors` for those stocks.

## Monthly data and monthly decisions

Use `convert_to_monthly(data, method)` with your own wide `data.frame` or
`data.table`. Supply one `Date` column of class `Date`, in increasing order
without duplicates, and one or more uniquely named numeric columns. The
columns can be any series, including prices, rates, indicators or flows.
Convert long ticker records to wide form and move an xts index into `Date` first.

```r
data("sample_prices_daily")
daily_prices <- sample_prices_daily
monthly_prices <- convert_to_monthly(daily_prices, method = "last")
```

| Data you have | Choose | Result for each observed calendar month |
|---|---|---|
| Prices or indicators | `"last"` or `"first"` | The entire last or first observed row |
| Levels | `"mean"` | Arithmetic mean of observations |
| Flows such as volume | `"sum"` | Sum of observations |
| Simple decimal returns | `"compound"` | Product of one plus each return, minus one |

One method applies to every series. Aggregate OHLC fields separately.
The selected row keeps its original date and missing values. Aggregates use
the last supplied date and propagate missing values in each affected series.
Partial months are included. Weekly input only identifies supplied observations.
Use completed periods for signals. CSV, Yahoo and SQL adapters use the last
observed calendar-month row for monthly output. Use `convert_to_nweeks()` for
anchored groups of weeks.

For daily valuation with monthly trading, **keep the daily table**.
`rebalance = "monthly"` makes a decision on each month's first observed date.
`trade_delay = 1` fills on the next observation. Shares then stay in place
between trades, subject to any stops. Each scheduled rebalance trades only
the difference between existing shares and the new target. If the desired
share counts match the holdings, no trade is needed.

`switch_weights(defensive, growth, use_b_condition = bull_market)` uses
growth when the signal is true and defensive otherwise, including missing
signals. Use `partial_blend = 0.5` to move halfway on true dates. Both tables
need identical dates and asset columns in the same order. Supply the signal
in that date order. Switching creates targets. The trading schedule still
determines when the portfolio can act.

## Limit how much the portfolio trades

Suppose you want to reallocate at most 20% each month. Keep daily prices
for valuation. Set the limit in `run_backtest()` so it uses the shares you
actually hold and the prices at execution.

```r
data(sample_prices_daily)
prices <- sample_prices_daily
leaders <- filter_top_n(calc_momentum(prices, lookback = 60), n = 5)
weights <- weight_equally(leaders)

portfolio <- run_backtest(
  prices, weights,
  rebalance = "monthly", trade_delay = 1,
  max_turnover = 0.20
)
head(portfolio$rebalance_turnover)
```

| Starting with 1,000 in equity | Bought | Sold | Reallocated |
|---|---:|---:|---:|
| Buy from cash | 200 | 0 | 20% |
| Sell into cash | 0 | 200 | 20% |
| Move from A to B | 200 | 200 | 20% |
| Restore a 60/40 split to 50/50 | 100 | 100 | 10% |

The larger of purchases and sales, measured at quotes, is divided by
equity immediately before the scheduled trades. Fees and slippage affect
cash separately on both sides. `Requested` is the desired fraction before
limiting whole-share orders. `Turnover` is the actual fraction. `Limited`
shows whether the engine scaled the orders. Rounding and available cash
can reduce trades further. Unused allowance expires. If a single share
costs more than the allowance, the engine cannot trade it.

The default `max_turnover = NULL` leaves trading unrestricted. Zero blocks
scheduled trades. A limit applies to the first investment and to scheduled
exits, so a zero target may take several rebalances to liquidate. Stop-loss
orders remain separate and unrestricted. `backtest_metrics(portfolio)$executed_turnover`
counts both sides including stops over the full backtest, so it can exceed
a per-rebalance limit.

To control only one component of a strategy, adjust its targets before
switching portfolios. This step operates on every supplied row, even if
the engine trades less frequently.

```r
targets <- data.frame(Date = as.Date("2025-01-01") + 0:3,
                      Fund = c(1, 1, 0, 0))
limited <- cap_turnover(targets, max_turnover = 0.20)
limited$Fund                 # 0.20, 0.40, 0.20, 0
turnover_by_date(limited)    # 0.20 on each row
```

Target changes start from cash and use the previous limited allocation.
Use the target and execution limits together only if both rules are intended.

## Cash and performance reports

```r
data(sample_prices_daily)
data(sample_benchmark)
daily_prices <- sample_prices_daily
momentum <- calc_momentum(daily_prices, lookback = 60)
leaders <- filter_top_n(momentum, n = 5)
portfolio_weights <- weight_equally(leaders)

portfolio <- run_backtest(
  daily_prices, portfolio_weights,
  rebalance = "monthly", trade_delay = 1,
  cash_rate = 0.04, metrics = TRUE
)
print(portfolio)
portfolio$metrics$sharpe_ratio

report <- backtest_metrics(portfolio, benchmark = sample_benchmark, risk_free_rate = 0.03)
plot(rolling_performance(portfolio, window = 126))
```

- `cash_rate` sets the annual effective rate paid on uninvested cash. The
  engine compounds it over elapsed days divided by 365.25 before trades,
  including during warmup. For changing rates supply an ordered `Date` and
  `Rate` table beginning by the first valuation. Rates apply from their dates.
- The default report is compact. `metrics = TRUE` stores the expanded report
  under `portfolio$metrics` and shows it when you print the result. Use
  `metrics = list(benchmark = sample_benchmark, risk_free_rate = 0.03, target_return = 0)`
  to save custom reporting choices. Calling `backtest_metrics()` afterwards
  works with either display mode and leaves trades unchanged.
- `backtest_metrics()` and the optimisation score `metric_sharpe()` use the
  arithmetic mean of periodic excess returns divided by their sample standard
  deviation, scaled by the square root of intervals per year. The effective
  annual risk-free rate is converted to a periodic return. It defaults to zero,
  independently of cash interest. `cagr_over_volatility` reports the separate
  growth-to-volatility ratio. Recalculate parameter rankings when changing score
  definitions. Historical scores belong to their original package versions.
- By default reporting starts at first fill, with entry costs in the first
  elapsed return and no artificial leading zero. Choose `period = "full"`
  to include warmup. All-cash paths use the full period. CAGR uses elapsed
  years. `periods_per_year` overrides only risk scaling and rate conversion.
  The default uses observed intervals per elapsed year. Scaling on uneven
  dates is approximate. Missing history or a zero denominator gives `NA`
  for undefined ratios.
- Sortino and Omega use `target_return`. Drawdown reporting includes Calmar,
  Ulcer index, time underwater and recovery days from the deepest trough.
  Historical VaR and expected shortfall use one-interval losses. A benchmark
  adds information ratio, tracking error and upside and downside capture.
  `rolling_performance()` uses completed intervals, so 126 requires 127 dates.
- Trading totals cover the full ledger. Purchase turnover divides buy notional
  by mean equity. Executed turnover counts both buys and sales. Annual turnover
  divides by elapsed full years. Commissions, slippage and cash interest are
  shown separately.

### Inspect daily movements between weekly observations

```r
data(sample_prices_weekly)
data(sample_prices_daily)
data(sample_benchmark)
momentum <- calc_momentum(sample_prices_weekly, lookback = 12)
weights <- weight_equally(filter_top_n(momentum, n = 5))
weekly <- run_backtest(sample_prices_weekly, weights)

report <- backtest_metrics(
  weekly, daily_prices = sample_prices_daily, benchmark = sample_benchmark
)
report$max_drawdown
plot(report$analysis)
```

The usual metric names now describe daily valuations. The additional
`report$analysis` contains the daily path, risk diagnostics and period
summaries. Existing `analyze_performance()` calls still return this object
for the same inputs and settings. Supply your benchmark explicitly here.
The older function defaults to SPY.

Use a complete, ordered daily table containing the original observations
and matching prices. The report carries holdings and cash between dates.
It never adds trades. A finer calendar defaults to 252 periods a year for
risk scaling. Set `periods_per_year` in the report to override it. Reported
turnover always uses the original ledger. For interest on cash or fills
between valuation dates, run the original simulation on daily prices and
set the desired trading schedule. A sparse account history cannot recover
those intervening balances.

## Parallel parameter searches

Set `n_cores = 2, seed = 42` in `run_param_grid()` or `run_walk_forward()`.
The default is one process. With more workers, parameter combinations run
in separate local R processes. Walk-forward windows stay chronological.
Use the same installed package on each worker. Pass external objects through
`builder_args` and qualify functions from other packages. A seed makes the
R random draws reproducible by grid row. Workers use extra memory and can
take longer for small jobs. Inspect `all_results` for failed grid rows.

## Execution and cost assumptions

The workflow separates data, signals/models, selection, weights and execution.
By default, `run_backtest()` considers targets on each price row and fills row t
at row t's supplied prices. Choose `rebalance` to restrict decision dates and
`trade_delay` to delay fills by supplied observations. Alternatively, lag the
signals explicitly with `panel_lag()`; avoid accidentally applying both lags. `ml_prepare_features()` lags features by one period; the
original quick-start momentum chain does not add a lag; the new monthly
example explicitly uses `trade_delay = 1`. Examples using same-row signals and
prices therefore require an explicit information-availability assumption. Repeating
target weights can generate trades as prices move; it does not mean holding
shares unchanged. An explicit monthly calendar does hold shares between trades.
On a weekly input grid, fitting an ML model every four rows
still permits weekly allocation updates. Prediction horizons and refit steps
must not be described as portfolio holding periods.

The engine tracks whole-share positions and residual cash, processes sales
before purchases, and limits purchases to available cash. Cash earns the
specified rate, zero by default. Portfolio returns include its weight. In `summary(result)`,
“Periods fully invested” counts observations with cash below 1% of initial
capital; it does not mean zero cash.

`portfolio_returns(weights, prices, cost_bps)` computes fractional target-weight
returns. The cost rate is basis points per bought or sold risky-asset notional:
initial purchases, full cash exits/re-entry, and drift-restoring trades count.
Targets at t earn the next interval's return. The endpoint charge multiplies
that interval's gross wealth factor; initial charges also multiply the first
returned interval. Final-row trades count. Dates must match exactly.

`pt_collect_results(..., turnover_method="executed")` instead uses the actual
whole-share transaction ledger. Bought plus sold amounts are divided by the
saved equity at each valuation; stop trades between valuations are assigned
to the next valuation. Net factors are `(1 + gross_return) * (1 - charge)`.
Its explicit `target` option uses `turnover_by_date()` including residual
cash and zero rows. `legacy_target` retains the historical asset-only
calculation, zero-row omission and additive deduction. The same cost in
basis points can give different charges on one-way target reallocation
and on two-sided executed amounts.

Those two cost routes are post-processing: targets, engine cash, shares and
subsequent orders are unchanged. Integrated costs instead use the separate
`run_backtest(commission_bps=..., slippage_bps=...)` arguments described above.
The collector rejects additional positive costs for an already net backtest.
`ml_backtest()` remains gross and rejects its previously ignored `turnover`
argument when non-NULL. For a limit after price drift, pass the weights
to `run_backtest()` with `max_turnover`.

`tune_ml_backtest()` forwards costs to `portfolio_returns()`.
`wf_sweep_tabular()` calculates one dated return path for both zero and positive
costs, then selects the same endpoint intervals per window. It does not charge
a new initial purchase simply because a reporting window begins.

## Forward-label availability

`make_labels()` records each forward target's actual endpoint date before
features are aligned. Rolling tabular and sequence fits only receive labels
whose endpoints have been observed at the fit cutoff. Sparse feature grids do
not shorten that horizon. Custom tabular labels require endpoint metadata or
an explicit `label_horizon` on their original grid; zero is an explicit assertion
of a contemporaneous target. Preserve metadata when transforming label panels.

Sequence cross-validation is forward-only. Training labels end before the
validation block starts, and validation outcomes must be observed by the outer
in-sample cutoff. Folds with no usable earlier training data are omitted.
These rules address label availability; they do not certify external feature
engineering, universe choice or parameter selection as free from look-ahead.

## Optional ML dependencies

Heavy ML packages remain in `Suggests`. Loading PortfolioTesteR and requesting
linear models do not require them. Explicit ridge/RF/XGBoost requests produce an
actionable error when their package is absent. Sequence requests retain their
linear fallback, now with a message and `requested_type`/`actual_type` fields.
No dependency is automatically installed. The advanced vignette chooses and
labels an available baseline; neural sections remain explicitly opt-in.

## Combine momentum and low volatility

Select the five stocks with the strongest momentum and the five with the
lowest volatility. Keep any stock that qualifies under either rule. The
example measures momentum over 12 four-week periods and estimates volatility
from 60 daily observations.

```r
strategy <- new.env()
sys.source(system.file("examples", "example_momentum_low_volatility.R",
                       package = "PortfolioTesteR"), envir = strategy)
allocation <- strategy$momentum_low_volatility(execute = FALSE)
tail(allocation$weights, 2)
```

The portfolio assigns 60% to positive momentum and 40% to inverse volatility.
If only one component can invest, it receives the whole allocation. If
neither can invest, the target is cash. Call `strategy$momentum_low_volatility()`
to include a whole-share backtest with same-row execution, zero trading costs
and zero cash interest.

For a weekly momentum example and a walk-forward parameter grid, open the
installed instructions with `file.show(system.file("reproducibility",
"STRATEGY_EXAMPLES.txt", package = "PortfolioTesteR"))`.

## Momentum availability

Use `calc_momentum(prices, lookback = 12, na_policy = "propagate")` when
selection must wait for defined endpoint momentum. The first 12 observations
are unavailable; an all-NA signal row produces no Top-N selection. Missing or
non-finite endpoint prices, a zero lagged denominator and non-finite calculated
returns are unavailable; genuine zero returns remain eligible. Intermediate
prices are not part of this endpoint-return availability rule.

`propagate` is now the default, including callers that omit `na_policy`, such
as ML feature and optimisation helpers. `legacy_zero` remains an explicit
compatibility option for momentum alone; it does not revert other changes in
this release.

Live trading and historical constituent services remain outside this package.
