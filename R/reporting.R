# One arithmetic Sharpe for return panels, reports and optimisation.
.pt_ratio <- function(num, den) {
  if (is.finite(num) && is.finite(den) && abs(den) > 1e-12) num / den else NA_real_
}

.pt_annual_threshold <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x <= -1)
    stop(name, " must be one finite annual fraction greater than -1.")
  x
}

.pt_ratios <- function(r, rate, rf = 0, target = 0) {
  .pt_annual_threshold(rf, "risk_free_rate")
  .pt_annual_threshold(target, "target_return")
  if (!length(r) || !is.finite(rate) || rate <= 0)
    return(list(sharpe_ratio = NA_real_, sortino_ratio = NA_real_,
                omega_ratio = NA_real_, downside_deviation = NA_real_))
  excess <- r - expm1(log1p(rf) / rate)
  gap <- r - expm1(log1p(target) / rate)
  downside <- sqrt(mean(pmin(gap, 0)^2))
  list(sharpe_ratio = .pt_ratio(mean(excess), stats::sd(excess)) * sqrt(rate),
       sortino_ratio = .pt_ratio(mean(gap), downside) * sqrt(rate),
       omega_ratio = .pt_ratio(sum(pmax(gap, 0)), -sum(pmin(gap, 0))),
       downside_deviation = downside * sqrt(rate))
}

.pt_option <- function(object, key, default) {
  value <- object[["metric_options"]][[key]]
  if (is.null(value)) default else value
}

.pt_window <- function(x, period, periods_per_year) {
  period <- match.arg(period, c("active", "full"))
  dates <- x$dates
  v <- as.numeric(x$portfolio_values)
  n <- length(v)
  if (!inherits(dates,"Date") || !n || n != length(dates) ||
      any(!is.finite(as.numeric(dates))) || any(diff(as.numeric(dates)) <= 0))
    stop("Reporting requires finite, strictly increasing Date values aligned with portfolio_values.")
  if (any(!is.finite(v) | v <= 0)) stop("Reporting requires positive finite equity.")
  if (!is.null(periods_per_year) && (!is.numeric(periods_per_year) ||
      length(periods_per_year) != 1L || !is.finite(periods_per_year) || periods_per_year <= 0))
    stop("periods_per_year must be NULL or one finite positive number.")
  first <- x$first_trade_idx
  no_trade <- is.null(first) || (length(first) == 1L && is.na(first))
  if (no_trade) first <- 1L
  if (length(first) != 1L || !is.finite(first) || first < 1 || first > n || first != floor(first))
    stop("Invalid first_trade_idx for reporting.")
  start <- if (period == "active") first else 1L
  idx <- seq.int(start, n)
  anchor <- if (start == 1L) x$initial_capital else x[["first_fill_equity"]]
  if (is.null(anchor)) anchor <- if (identical(x$execution$returns_basis, "net")) x$initial_capital else v[start]
  years <- as.numeric(dates[n] - dates[start]) / 365.25
  full_years <- as.numeric(dates[n] - dates[1L]) / 365.25
  rate <- if (!is.null(periods_per_year)) periods_per_year else
    if (years > 0) (length(idx)-1L)/years else NA_real_
  values <- v[idx]
  # The first instantaneous fill is part of the first elapsed return.
  # Keep the actual marked equity separately for initial drawdown.
  path <- values
  path[1L] <- anchor
  r <- diff(path)/head(path,-1L)
  gaps <- diff(as.numeric(dates[idx]))
  list(r = r, rate = rate, idx = idx, anchor = anchor, values = values, dates = dates[idx],
       annualisation = list(
         period = if (no_trade) "full" else period, year_days = 365.25,
         start = dates[start], end = dates[n], years = years,
         active_start = if (no_trade) as.Date(NA) else dates[first],
         active_end = if (no_trade) as.Date(NA) else dates[n],
         active_years = if (no_trade) 0 else as.numeric(dates[n] - dates[first])/365.25,
         full_start = dates[1L], full_end = dates[n], full_years = full_years,
         return_intervals = length(r), periods_per_year = rate,
         frequency_source = if (is.null(periods_per_year)) "observed intervals / elapsed years" else "caller supplied",
         unequal_intervals = length(unique(gaps)) > 1L,
         risk_scaling = "sample SD times sqrt(periods_per_year), approximate on uneven dates",
         ratio_definition = "mean periodic excess / SD of excess times sqrt(periods_per_year)"))
}

.pt_reporting_stats <- function(x, periods_per_year = NULL,
                                risk_free_rate = .pt_option(x, "risk_free_rate", 0),
                                target_return = .pt_option(x, "target_return", 0),
                                period = .pt_option(x, "period", "active"), ledger = x) {
  if (is.null(periods_per_year)) periods_per_year <- .pt_option(x,"periods_per_year",NULL)
  w <- .pt_window(x, period, periods_per_year)
  y <- w$annualisation$years
  fy <- w$annualisation$full_years
  total <- tail(w$values,1L)/w$anchor - 1
  cagr <- if (y > 0) (1+total)^(1/y)-1 else NA_real_
  vol <- stats::sd(w$r) * sqrt(w$rate)
  ratios <- .pt_ratios(w$r, w$rate, risk_free_rate, target_return)
  tx <- x$transactions
  buys <- sum(abs(tx$Value[tx$Shares > 0]))
  turnover <- if (fy > 0) buys / mean(ledger$portfolio_values) / fy else NA_real_
  dd <- calculate_drawdowns(c(w$anchor,w$values))[-1L]
  c(list(total_return = total, annualized_return = cagr, volatility = vol,
         risk_free_rate = risk_free_rate, target_return = target_return,
         cagr_over_volatility = .pt_ratio(cagr,vol),
         max_drawdown = min(dd), annual_purchase_turnover = turnover,
         annualisation = w$annualisation),ratios,list(window = w, drawdowns = dd))
}

.pt_benchmark_prices <- function(b, x) {
  if (is.null(b)) return(NULL)
  if (is.character(b) && length(b) == 1L && b %in% x$symbols) b <- x$prices[[b]]
  if (is.data.frame(b)) {
    if (ncol(b) != 2L || !"Date" %in% names(b)) stop("Use Date and one benchmark price column.")
    .pt_check_dates(b$Date, "benchmark")
    b <- b[[setdiff(names(b),"Date")]][match(x$dates, b$Date)]
  }
  if (!is.numeric(b) || !is.null(dim(b)) || length(b) != length(x$dates) ||
      any(!is.finite(b) | b <= 0)) stop("Provide positive benchmark prices aligned to every valuation date.")
  as.numeric(b)
}

.pt_relative <- function(r, bm, rate) {
  active <- r - bm
  capture <- function(mask) {
    if (!any(mask)) return(NA_real_)
    .pt_ratio(mean(r[mask]),mean(bm[mask]))
  }
  list(information_ratio = .pt_ratio(mean(active),stats::sd(active))*sqrt(rate),
       tracking_error = stats::sd(active)*sqrt(rate),
       upside_capture = capture(bm > 0), downside_capture = capture(bm < 0))
}

.pt_drawdown_stats <- function(dd, dates) {
  underwater <- dd < 0
  longest <- 0L
  if (any(underwater)) {
    begin <- which(diff(c(FALSE,underwater)) == 1)
    end <- which(diff(c(underwater,FALSE)) == -1)
    longest <- max(end - begin + 1L)
  }
  trough <- which.min(dd)
  recovered <- which(seq_along(dd) > trough & !underwater)[1L]
  recovery <- if (!any(underwater)) 0 else if (is.na(recovered)) NA_real_ else
    as.numeric(dates[recovered] - dates[trough])
  list(ulcer_index = sqrt(mean(dd^2)), time_underwater = mean(underwater),
       longest_underwater_periods = longest, recovery_days = recovery)
}

.pt_tail <- function(r, confidence) {
  if (!is.numeric(confidence) || length(confidence) != 1L || !is.finite(confidence) ||
      confidence <= 0 || confidence >= 1) stop("confidence_level must be between 0 and 1.")
  if (!length(r)) return(list(value_at_risk = NA_real_, expected_shortfall = NA_real_))
  cutoff <- as.numeric(stats::quantile(r, 1-confidence, names=FALSE))
  list(value_at_risk = -cutoff, expected_shortfall = -mean(r[r <= cutoff]))
}

.pt_shape <- function(r) {
  centered <- r - mean(r)
  scale <- sqrt(mean(centered^2))
  if (!is.finite(scale) || scale <= 1e-12)
    return(list(skewness = NA_real_, excess_kurtosis = NA_real_))
  z <- centered / scale
  list(skewness = mean(z^3), excess_kurtosis = mean(z^4) - 3)
}

#' Report performance on the original dates or with daily monitoring
#'
#' @param result A result from [run_backtest()].
#' @param periods_per_year Optional positive frequency for volatility and ratios.
#'   By default use elapsed return intervals per year (365.25 days).
#' @param risk_free_rate Effective annual risk-free fraction for Sharpe. Default 0.
#' @param benchmark Optional symbol in prices, positive price vector in valuation
#'   order, or Date plus one price column covering all valuation dates.
#' @param confidence_level Tail confidence between 0 and 1. Default 0.95.
#' @param period "active" from first fill (default), or "full" including warmup.
#'   An all-cash path uses the full window.
#' @param target_return Effective annual minimum return for Sortino and Omega.
#'   Defaults to 0, separately from the Sharpe risk-free rate.
#' @param daily_prices Optional wide daily price table with increasing Date
#'   values and the traded assets. Include the original valuations at their
#'   original dates. A benchmark symbol may be an extra column. When monitoring
#'   daily, benchmark vectors must match the daily window, including warmup.
#' @details Omitted options inherit the settings stored by run_backtest.
#'   The initial fill cost enters the first elapsed interval. There is no
#'   artificial initial zero. Sharpe uses arithmetic mean excess divided by
#'   sample SD of excess times the square root of frequency. Sortino uses
#'   mean excess over target and root mean squared shortfall over all intervals,
#'   with the same scaling. Omega divides aggregate gains above the target
#'   by aggregate shortfalls. Annual thresholds are compounded down to a period.
#'   CAGR uses elapsed calendar years. Uneven spacing makes frequency scaling
#'   approximate. Undefined ratios and recovery from an unrecovered trough are NA.
#'   The legacy style of CAGR divided by volatility is called cagr_over_volatility.
#'   Calmar uses CAGR divided by absolute maximum drawdown. Ulcer index is
#'   root mean squared drawdown. Time underwater is the fraction of valuations
#'   below peak. Recovery days run from the deepest trough to its prior peak.
#'   Historical VaR and expected shortfall are one-interval losses (negative
#'   return quantile and negative mean at or below it). Shape uses population
#'   central moments and excess kurtosis. Capture is the ratio of arithmetic
#'   mean returns conditional on positive or negative benchmark returns.
#'   Information ratio uses annualised mean active return over tracking error.
#'   Trading, commission, slippage, and cash-interest totals cover the full ledger.
#'   Executed turnover is total absolute filled value divided by mean equity.
#'   It counts both sides and stop orders. To check the one-way trading
#'   limit use the backtest's rebalance_turnover table instead.
#'   Its annual version and purchase-only turnover divide by full elapsed years.
#'   User-supplied cash interest affects holdings. Risk-free and target rates
#'   affect reporting only. Daily monitoring carries recorded shares and cash
#'   between observations without placing orders. A finer calendar uses 252
#'   intervals per year unless overridden. CAGR still uses elapsed time.
#'   Use the original daily backtest for accounts with accrued cash interest or
#'   trades between observations. Turnover always uses the original ledger.
#' @return Named list of ratios, risk, return, transaction and timing statistics.
#'   Benchmark metrics are included only when a benchmark is supplied.
#'   With daily_prices, the same fields report daily monitoring and the
#'   additional analysis element holds the [analyze_performance()] object
#'   with its daily path, period summaries, risk diagnostics and plots.
#' @export
#' @examples
#' data(sample_prices_weekly)
#' prices <- sample_prices_weekly
#' weights <- weight_equally(filter_top_n(calc_momentum(prices, 12), 5))
#' portfolio <- run_backtest(prices, weights, metrics = TRUE)
#' data(sample_benchmark)
#' backtest_metrics(portfolio, benchmark = sample_benchmark)$information_ratio
#' data(sample_prices_daily)
#' report <- backtest_metrics(portfolio, daily_prices = sample_prices_daily,
#'                            benchmark = sample_benchmark)
#' report$max_drawdown
#' head(report$analysis$daily$values)
backtest_metrics <- function(result, periods_per_year = NULL,
                             risk_free_rate = .pt_option(result,"risk_free_rate",0),
                             benchmark = .pt_option(result,"benchmark",NULL),
                             confidence_level = .pt_option(result,"confidence_level",0.95),
                             period = .pt_option(result,"period","active"),
                             target_return = .pt_option(result,"target_return",0),
                             daily_prices = NULL) {
  # Resolve inherited options against the original result before making a view.
  ledger <- result
  if (!is.null(daily_prices)) {
    monitor <- .pt_daily_view(ledger, daily_prices)
    result <- monitor$view
    # A saved weekly scaling factor belongs to the weekly path.
    monitor$daily_default <- monitor$reconstructed && is.null(periods_per_year)
    if (monitor$daily_default) periods_per_year <- 252
  }
  m <- .pt_reporting_stats(result, periods_per_year, risk_free_rate, target_return, period, ledger)
  if (!is.null(daily_prices) && monitor$daily_default)
    m$annualisation$frequency_source <- "daily monitoring default (252)"
  w <- m$window
  r <- w$r
  dd <- m$drawdowns
  m$window <- m$drawdowns <- NULL
  m$win_rate <- if (length(r)) mean(r > 0) else NA_real_
  m$avg_win <- if (any(r > 0)) mean(r[r > 0]) else NA_real_
  m$avg_loss <- if (any(r < 0)) mean(r[r < 0]) else NA_real_
  m$total_trades <- nrow(result$transactions)
  m$warmup_periods <- result$warmup_periods
  m$active_periods <- result$active_periods
  m$calmar_ratio <- .pt_ratio(m$annualized_return, abs(m$max_drawdown))
  m$confidence_level <- confidence_level
  m <- c(m,.pt_drawdown_stats(dd, w$dates),.pt_tail(r, confidence_level),.pt_shape(r))
  b <- .pt_benchmark_prices(benchmark, result)
  if (!is.null(b)) {
    selected <- b[w$idx]
    m <- c(m,.pt_relative(r, diff(selected)/head(selected,-1L), w$rate))
  }
  m$executed_turnover <- sum(abs(result$transactions$Value))/mean(ledger$portfolio_values)
  m$annual_executed_turnover <- .pt_ratio(m$executed_turnover, w$annualisation$full_years)
  m$commission_paid <- sum(result$costs$Commission)
  m$slippage_paid <- sum(result$costs$Slippage)
  m$total_execution_cost <- m$commission_paid + m$slippage_paid
  m$cash_interest <- sum(result$cash_interest)
  if (!is.null(daily_prices)) {
    label <- if (is.character(benchmark)) benchmark else "Benchmark"
    m$analysis <- .pt_daily_details(ledger, monitor, m, w, b, label)
  }
  m
}
