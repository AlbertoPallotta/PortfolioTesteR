# risk_analysis.R
# Risk analysis and regime detection functions

#library(data.table)
#' Convert Continuous Indicator to Discrete Regimes
#'
#' @description
#' Transforms continuous indicators into discrete regime categories.
#'
#' @param indicator Numeric vector or data frame with indicator values
#' @param breakpoints Numeric vector of breakpoints
#' @param labels Optional character vector of regime names
#' @param use_percentiles Use percentiles instead of fixed breakpoints (default: FALSE)
#'
#' @param percentile_scope With percentiles, use observations through the
#'   current date by default. Use "full_sample" for retrospective descriptions
#'   only. It can use future values and is unsuitable for trading decisions.
#' @return A factor in input order. Missing observations stay missing.
#'   A value on a boundary belongs to the lower bucket. Tied percentile
#'   boundaries can leave buckets empty.
#' @export
#' @examples
#' data("sample_prices_weekly")
#' data(sample_benchmark)
#' index_prices <- sample_benchmark[match(sample_prices_weekly$Date, sample_benchmark$Date), ]
#' vol <- calc_rolling_volatility(index_prices, lookback = 20)
#' # Weekly volatility in percent
#' regimes <- create_regime_buckets(vol$SimIndex * 100, c(1.5, 2.5))
#' table(regimes)
#'
#' # Compare each observation with the median up to and including that date.
#' market_volatility <- c(12, 10, 22, 8)
#' regime <- create_regime_buckets(
#'   market_volatility, breakpoints = 50, use_percentiles = TRUE
#' )
#' data.frame(market_volatility, regime)
#' # See combine_weights() for a strategy that reduces exposure on high dates.
create_regime_buckets <- function(indicator, breakpoints, labels = NULL, use_percentiles = FALSE,
                                  percentile_scope = c("expanding", "full_sample")) {
  percentile_scope <- match.arg(percentile_scope)
  # Convert continuous indicator into discrete regime buckets
  #
  # Args:
  #   indicator: Numeric vector or single-column data.frame with values to bucket
  #   breakpoints: Numeric vector of breakpoints
  #   labels: Character vector of labels for each bucket (optional)
  #   use_percentiles: If TRUE, breakpoints are percentiles (0-100)
  #                   If FALSE, breakpoints are absolute values (default)

  # Extract values if input is a data structure
  if (is.data.frame(indicator) || is.data.table(indicator)) {
    if (ncol(indicator) > 1) {
      stop("create_regime_buckets: indicator must be a single column")
    }
    values <- indicator[[1]]
  } else {
    values <- indicator
  }

  if (!is.numeric(breakpoints) || any(!is.finite(breakpoints)) ||
      is.unsorted(breakpoints, strictly = TRUE))
    stop("Supply strictly increasing finite breakpoints.")
  if (use_percentiles && any(breakpoints <= 0 | breakpoints >= 100))
    stop("Percentile breakpoints must be between 0 and 100")
  n_buckets <- length(breakpoints) + 1L
  if (is.null(labels)) {
    if (n_buckets == 2) {
      labels <- c("low", "high")
    } else if (n_buckets == 3) {
      labels <- c("low", "normal", "high")
    } else if (n_buckets == 4) {
      labels <- c("low", "normal", "elevated", "extreme")
    } else {
      labels <- paste0("bucket_", 1:n_buckets)
    }
  }

  # Check label count
  if (length(labels) != n_buckets) {
    stop(sprintf("create_regime_buckets: need %d labels but got %d",
                 n_buckets, length(labels)))
  }

  if (!use_percentiles)
    return(cut(values, breaks = c(-Inf, breakpoints, Inf), labels = labels, include.lowest = TRUE))

  bounds <- function(x) stats::quantile(x, probs = breakpoints / 100, na.rm = TRUE,
                                        names = FALSE)
  valid <- which(is.finite(values))
  bucket <- rep(NA_integer_, length(values))
  if (length(valid)) {
    history <- values[valid]
    if (percentile_scope == "full_sample") {
      bucket[valid] <- 1L + findInterval(history, bounds(history), left.open = TRUE)
    } else {
      bucket[valid] <- vapply(seq_along(history), function(i)
        1L + sum(history[i] > bounds(history[seq_len(i)])), integer(1))
    }
  }
  regimes <- factor(bucket, levels = seq_len(n_buckets), labels = labels)
  return(regimes)
}
