# Internal helpers for portfolio calculations and input validation.

.pt_integer <- function(x, name, minimum = 0L) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x < minimum || x != floor(x)) stop(name, " must be an integer >= ", minimum, call. = FALSE)
  as.integer(x)
}

.pt_check_dates <- function(dates, context) {
  if (!inherits(dates, "Date") || anyNA(dates) || anyDuplicated(dates) ||
      is.unsorted(dates)) stop(context, ": dates must be unique, increasing, nonmissing Date values.", call. = FALSE)
}

# Match by formation date: a sparse feature grid must not shorten a label's
# original horizon. make_labels stores endpoint dates before any intersection.
.pt_label_end_dates <- function(labels, label_horizon = NULL) {
  .pt_check_dates(labels$Date, "labels")
  meta <- attr(labels, "label_end_dates", exact = TRUE)
  if (is.null(label_horizon) && !is.null(meta)) {
    .pt_check_dates(meta$Date, "label endpoint metadata")
    if (!inherits(meta$LabelEnd, "Date")) stop("LabelEnd metadata must contain Date values.")
    idx <- match(labels$Date, meta$Date)
    if (anyNA(idx)) stop("Missing endpoint metadata for label dates.")
    ends <- meta$LabelEnd[idx]
    if (any(ends < labels$Date, na.rm = TRUE)) stop("Label endpoints precede formation dates.")
    return(data.frame(Date = labels$Date, LabelEnd = ends))
  }
  if (is.null(label_horizon)) stop("Label availability is unknown: use make_labels() or supply label_horizon on the original label grid. Use 0 only for explicitly contemporaneous labels.", call. = FALSE)
  h <- .pt_integer(label_horizon, "label_horizon")
  n <- nrow(labels)
  ends <- rep(as.Date(NA), n)
  if (h < n) ends[seq_len(n - h)] <- labels$Date[seq.int(h + 1L, n)]
  data.frame(Date = labels$Date, LabelEnd = ends)
}

.pt_mature_rows <- function(dates, endpoints, lo, hi) {
  rows <- seq.int(lo, hi)
  ends <- endpoints$LabelEnd[match(dates[rows], endpoints$Date)]
  rows[!is.na(ends) & ends <= dates[hi]]
}

.pt_selection_exposure <- function(selected) {
  M <- as.matrix(selected[, setdiff(names(selected), "Date"), drop = FALSE])
  M[is.na(M)] <- 0
  if (any(!is.finite(M)) || any(M < 0 | M > 1))
    stop("Selection entries must be between zero and one.", call. = FALSE)
  if (!nrow(M)) return(numeric())
  exposure <- apply(M, 1L, max)
  for (i in seq_len(nrow(M))) {
    positive <- M[i, M[i, ] > 0]
    if (length(positive) && any(abs(positive - exposure[i]) > 1e-12))
      stop("Fractional selections must use one common exposure per row; apply asset weights after selection.", call. = FALSE)
  }
  exposure
}

.pt_binary_selection <- function(selected) {
  D <- data.table::as.data.table(data.table::copy(selected))
  for (nm in setdiff(names(D), "Date")) D[[nm]] <- as.numeric(!is.na(D[[nm]]) & D[[nm]] > 0)
  D
}

.pt_scale_allocation <- function(weights, exposure) {
  for (nm in setdiff(names(weights), "Date")) weights[[nm]] <- weights[[nm]] * exposure
  weights
}

.pt_executed_turnover <- function(result) {
  dates <- result$dates
  .pt_check_dates(dates, "backtest")
  values <- as.numeric(result$portfolio_values)
  if (length(values) != length(dates) || any(!is.finite(values) | values <= 0))
    stop("Executed turnover requires positive finite portfolio valuations.")
  amounts <- numeric(length(dates))
  tx <- result$transactions
  if (nrow(tx)) {
    if (anyNA(tx$Date) || any(!is.finite(tx$Value)) ||
        any(tx$Date < dates[1L] | tx$Date > tail(dates, 1L))) stop("Transactions outside valuation dates or with invalid amounts.")
    # Intraperiod stop trades belong to the interval ending at the next valuation.
    bucket <- findInterval(as.numeric(tx$Date), as.numeric(dates))
    exact <- tx$Date == dates[bucket]
    bucket[!exact] <- bucket[!exact] + 1L
    totals <- rowsum(abs(tx$Value), bucket, reorder = FALSE)
    amounts[as.integer(rownames(totals))] <- totals[, 1L]
  }
  data.table::data.table(Date = dates, turnover = amounts / values)
}

.pt_cost_rate <- function(bps) {
  if (!is.numeric(bps) || length(bps) != 1L || !is.finite(bps) || bps < 0)
    stop("cost_bps must be one finite non-negative number.", call. = FALSE)
  bps / 10000
}

.pt_net_returns <- function(gross, charges) {
  if (length(gross) != length(charges) || any(!is.finite(charges) | charges < 0 | charges >= 1))
    stop("Cost deductions must be finite fractions in [0, 1).", call. = FALSE)
  (1 + gross) * (1 - charges) - 1
}

# Date storage can be integer or double. Use the same calendar and row order.
.pt_same_dates <- function(a, b) {
  inherits(a, "Date") && inherits(b, "Date") &&
    !anyNA(a) && !anyNA(b) && identical(as.numeric(a), as.numeric(b))
}
