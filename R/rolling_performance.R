#' Rolling portfolio performance on completed valuation intervals
#'
#' @inheritParams backtest_metrics
#' @param window Number of elapsed return intervals in each trailing window.
#' @param metrics One or more of "sharpe", "sortino", "volatility", "return",
#'   "max_drawdown" and "omega". Return is cumulative over the window.
#' @details Each row ends on its Date. No centred or future observations are
#'   used. A window of 12 uses 13 valuations. Without a frequency override,
#'   scaling uses calendar time in that specific window.
#' @return A data.frame of class rolling_performance. Use plot() to view it.
#' @export
#' @examples
#' data("sample_prices_weekly")
#' prices <- as.data.frame(sample_prices_weekly)[1:40, 1:5]
#' momentum <- calc_momentum(prices, lookback = 4)
#' weights <- weight_equally(filter_top_n(momentum, n = 2))
#' portfolio <- run_backtest(prices, weights)
#' # Inspect the return and drawdown over each trailing 12 weeks.
#' rolling <- rolling_performance(portfolio, window = 12,
#'                                metrics = c("return", "max_drawdown"))
#' tail(rolling)
rolling_performance <- function(result, window = 252L,
                                metrics = c("sharpe","sortino","volatility"),
                                risk_free_rate = .pt_option(result,"risk_free_rate",0),
                                target_return = .pt_option(result,"target_return",0),
                                period = .pt_option(result,"period","active"),
                                periods_per_year = .pt_option(result,"periods_per_year",NULL)) {
  window <- .pt_integer(window, "window", 2L)
  valid <- c("sharpe","sortino","volatility","return","max_drawdown","omega")
  if (!is.character(metrics) || !length(metrics) || anyDuplicated(metrics) ||
      !all(metrics %in% valid)) stop("Choose unique rolling metrics from: ",paste(valid,collapse=", "))
  if (is.null(periods_per_year)) periods_per_year <- .pt_option(result,"periods_per_year",NULL)
  w <- .pt_window(result, period, periods_per_year)
  if (window > length(w$r)) stop("window exceeds available return intervals.")
  ends <- seq.int(window,length(w$r))
  rows <- lapply(ends,function(j) {
    start <- j-window+1L
    r <- w$r[start:j]
    rate <- if (!is.null(periods_per_year)) periods_per_year else
      window * 365.25 / as.numeric(w$dates[j+1L]-w$dates[start])
    ratios <- .pt_ratios(r,rate,risk_free_rate,target_return)
    equity <- w$values[start:(j+1L)]
    if (start == 1L) equity <- c(w$anchor,equity)
    c(sharpe = ratios$sharpe_ratio, sortino = ratios$sortino_ratio,
      volatility = stats::sd(r)*sqrt(rate), return = prod(1+r)-1,
      max_drawdown = min(calculate_drawdowns(equity)), omega = ratios$omega_ratio)[metrics]
  })
  out <- data.frame(Date=w$dates[ends+1L],do.call(rbind,rows),check.names=FALSE)
  class(out) <- c("rolling_performance","data.frame")
  out
}

#' Plot each requested rolling metric on its own scale
#' @param x Result of [rolling_performance()].
#' @param ... Extra graphical arguments passed to plot.
#' @return The input invisibly.
#' @export
plot.rolling_performance <- function(x, ...) {
  old <- graphics::par(mfrow=c(ncol(x)-1L,1L),mar=c(3,4,2,1))
  on.exit(graphics::par(old))
  for (key in names(x)[-1L]) {
    v <- x[[key]]
    if (!any(is.finite(v))) {
      graphics::plot.new()
      graphics::title(main=paste(key,"(unavailable)"))
    } else graphics::plot(x$Date,v,type=if (length(v)>1L) "l" else "p",
                          xlab="",ylab=key,...)
  }
  invisible(x)
}
