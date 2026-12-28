# The larger side is half the total absolute change including residual cash.
# Cash funds net purchases and receives net sales.
.pt_one_way <- function(change) {
  max(sum(change[change > 0]), -sum(change[change < 0]))
}

.pt_check_turnover <- function(x) {
  if (!is.numeric(x) || length(x)!=1L || !is.null(dim(x)) ||
      !is.finite(x) || x < 0 || x > 1)
    stop("max_turnover must be one finite fraction between zero and one.")
}

.pt_turnover_targets <- function(weights) {
  if (!is.data.frame(weights) || !"Date" %in% names(weights) ||
      ncol(weights)<2L || anyDuplicated(names(weights)))
    stop("Supply Date and uniquely named numeric asset columns.")
  .pt_check_dates(weights$Date, "weights")
  assets <- setdiff(names(weights),"Date")
  m <- as.matrix(as.data.frame(weights)[assets])
  if (!is.numeric(m) || any(!is.finite(m)) || any(m < 0) || any(rowSums(m)>1+1e-10))
    stop("Target weights must be finite, nonnegative, with sums <= 1.")
  storage.mode(m) <- "double"
  m
}

#' Limit changes in target weights before trading
#'
#' @param weights A wide data.frame or data.table with increasing, unique
#'   Date values and one nonnegative numeric column per asset. Rows may sum
#'   to less than one. The balance is held in cash.
#' @param max_turnover Maximum fraction to move on each input row, from 0
#'   to 1. The default 0.20 allows 20 percent of capital to be reallocated.
#' @details Start in cash. On each row, move from the previous limited
#'   weights towards the new targets in proportion to the requested changes.
#'   Investing 20 percent from cash, selling 20 percent to cash, and moving
#'   20 percent from one asset to another each use 20 percent turnover.
#'   This operation processes every input row, even when the eventual
#'   backtest trades monthly. Apply it before [switch_weights()] to limit
#'   one component, or after switching to limit the combined target series.
#'   To limit trades after price movements use max_turnover in [run_backtest()].
#' @return A data.table of limited target weights with unchanged dates.
#'   Inspect the changes with [turnover_by_date()].
#' @export
#' @examples
#' targets <- data.frame(Date = as.Date("2025-01-01") + 0:3,
#'                       Fund = c(1, 1, 0, 0))
#' limited <- cap_turnover(targets, max_turnover = 0.20)
#' limited$Fund  # 0.20, 0.40, 0.20, 0
#' turnover_by_date(limited)
cap_turnover <- function(weights, max_turnover = 0.2) {
  .pt_check_turnover(max_turnover)
  m <- .pt_turnover_targets(weights)
  previous <- numeric(ncol(m))
  for (i in seq_len(nrow(m))) {
    delta <- m[i,] - previous
    amount <- .pt_one_way(delta)
    if (amount > max_turnover)
      m[i,] <- previous + delta * (max_turnover/amount)
    previous <- m[i,]
  }
  out <- ensure_dt_copy(weights)
  for (key in colnames(m)) data.table::set(out,j=key,value=m[,key])
  out
}

#' Measure the fraction reallocated between successive target portfolios
#'
#' @inheritParams cap_turnover
#' @details Start with all capital in cash. For each pair of targets, take
#'   the larger of total increases and total decreases across assets. This
#'   equals half the sum of absolute weight changes including residual cash.
#'   Keep the supplied exposures. A move from 40 to 80 percent invested in
#'   one asset has turnover 0.40. Prices, fees and rounding play no role here.
#'   For filled trades inspect the rebalance_turnover table from [run_backtest()].
#' @return A data.table with Date and turnover as a fraction of capital.
#' @export
#' @examples
#' weights <- data.frame(Date = as.Date("2025-01-01") + 0:2,
#'                       A = c(0.5, 0.3, 0), B = c(0.5, 0.7, 0))
#' turnover_by_date(weights)  # 1.0, 0.2, 1.0
turnover_by_date <- function(weights) {
  m <- .pt_turnover_targets(weights)
  previous <- numeric(ncol(m))
  amount <- numeric(nrow(m))
  for (i in seq_len(nrow(m))) {
    amount[i] <- .pt_one_way(m[i,] - previous)
    previous <- m[i,]
  }
  data.table::data.table(Date=weights$Date,turnover=amount)
}

# Scale the proposed whole-share orders by one common fraction. Allocate
# remaining shares by fractional remainder within each side's scaled budget.
.pt_limit_rebalance <- function(orders, quotes, requested, budget) {
  if (requested <= budget) return(orders)
  if (budget == 0) return(orders * 0)
  scale <- budget / requested
  ideal <- abs(orders) * scale
  units <- floor(ideal)
  remainder <- ideal - units
  for (side in list(which(orders<0),which(orders>0))) {
    if (!length(side)) next
    room <- min(budget, sum(abs(orders[side])*quotes[side])*scale) -
      sum(units[side]*quotes[side])
    candidates <- side[remainder[side]>0]
    for (j in candidates[order(remainder[candidates],decreasing=TRUE)]) {
      if (quotes[j] <= room) {
        units[j] <- units[j]+1
        room <- room-quotes[j]
      }
    }
  }
  sign(orders)*units
}
