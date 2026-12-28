#' Convert a wide dated numeric panel to calendar months
#'
#' @param data A data.frame or data.table with a Date column of class Date,
#'   strictly increasing unique dates and one or more uniquely named numeric
#'   series. Supply one row per observed date, not long-form ticker rows.
#' @param method "last" or "first" selects a whole observed row (e.g. prices).
#'   "mean" averages levels, "sum" adds flows, and "compound" compounds simple
#'   decimal returns. One method applies to all columns.
#' @details Returns one row per observed calendar month, including partial
#'   first and final months. The Date is the actual observation for first/last,
#'   or the last supplied observation for an aggregate. No dates are invented.
#'   NA values on the selected row remain NA. A missing input to an aggregate
#'   makes that series NA for the month. No interpolation or backfilling.
#'   Weekly input can only identify the last supplied weekly observation.
#'   Use completed months when forming signals and allow time for execution.
#'   For OHLC bars, each field needs its own appropriate aggregation.
#' @return A wide data.table with the original series names.
#' @export
#' @examples
#' data(sample_prices_daily)
#' monthly_prices <- convert_to_monthly(sample_prices_daily, method = "last")
#' head(monthly_prices)
convert_to_monthly <- function(data, method = c("last", "first", "mean", "sum", "compound")) {
  method <- match.arg(method)
  if (!is.data.frame(data) || !"Date" %in% names(data) || !nrow(data) ||
      ncol(data) < 2L || anyDuplicated(names(data)) || any(!nzchar(names(data))))
    stop("Supply a wide nonempty data frame with Date and uniquely named numeric series.")
  .pt_check_dates(data$Date, "monthly input")
  x <- as.data.frame(data)
  cols <- setdiff(names(x), "Date")
  valid <- vapply(x[cols], function(v) is.numeric(v) && is.null(dim(v)) &&
                    all(is.finite(v) | is.na(v)), logical(1))
  if (!all(valid)) stop("Each series must be numeric, with finite or missing values.")
  key <- format(x$Date, "%Y-%m")
  rows <- which(!duplicated(key, fromLast = method != "first"))
  out <- x[rows, c("Date", cols), drop = FALSE]
  if (!method %in% c("first", "last")) {
    groups <- split(seq_len(nrow(x)), key)
    for (nm in cols) {
      v <- x[[nm]]
      if (method == "compound" && any(v < -1, na.rm = TRUE))
        stop("Compound requires simple decimal returns of at least -1.")
      out[[nm]] <- unname(vapply(groups, function(idx) {
        z <- v[idx]
        if (anyNA(z)) return(NA_real_)
        switch(method, mean = mean(z), sum = sum(z), compound = prod(1 + z) - 1)
      }, numeric(1)))
    }
  }
  data.table::as.data.table(out)
}

# Cumulative log growth lets the engine credit cash at every actual event,
# including stops between price observations and intervening changes in rate.
.pt_cash_curve <- function(rate, dates) {
  if (is.data.frame(rate)) {
    if (!identical(sort(names(rate)), c("Date", "Rate")) || !nrow(rate))
      stop("Dated cash_rate requires Date and Rate columns.")
    .pt_check_dates(rate$Date, "cash_rate")
    if (rate$Date[1L] > dates[1L]) stop("cash_rate must be known by the first valuation.")
    knots <- as.numeric(rate$Date)
    rate <- rate$Rate
  } else {
    if (length(rate) != 1L) stop("Use one annual cash_rate or a Date and Rate table.")
    knots <- as.numeric(dates[1L])
  }
  if (!is.numeric(rate) || any(!is.finite(rate) | rate <= -1))
    stop("Cash rates must be finite annual fractions greater than -1.")
  if (all(rate == 0)) return(NULL)
  slope <- log1p(rate) / 365.25
  accumulated <- c(0, cumsum(diff(knots) * head(slope, -1L)))
  function(date) {
    t <- as.numeric(date)
    i <- findInterval(t, knots)
    accumulated[i] + (t - knots[i]) * slope[i]
  }
}
