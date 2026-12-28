
# ---- Data & leakage control -------------------------------------------------
utils::globalVariables(c("Date"))
# Internal: rough memory estimate for seq designs (to avoid freezing RStudio)
.seq_mem_warn <- function(n_samples, steps, p, max_bytes = 1e8) {
  est_bytes <- as.numeric(n_samples) * as.numeric(steps) * as.numeric(p) * 8  # 8 bytes per double
  if (!is.finite(est_bytes)) return(invisible(est_bytes))
  if (est_bytes > max_bytes) {
    warning(sprintf(
      "Sequence design may be large: ~%.1f MB (samples=%s, steps=%s, features=%s).",
      est_bytes / 1e6, n_samples, steps, p
    ))
  }
  invisible(est_bytes)
}

#' Join multiple panels on intersecting dates (unique symbol names)
#'
#' Align and join a list of wide panels on their common dates. Each input
#' panel must have one \code{Date} column and a disjoint set of symbol columns.
#'
#' @details
#' All panels are first aligned to the intersection of their \code{Date} values.
#' Symbol names must be unique across panels; if the same symbol appears in
#' multiple inputs, an error is raised.
#'
#' @param panels List of wide panels (\code{data.frame} or \code{data.table}), each with columns \code{Date} + symbols.
#'
#' @return A \code{data.table} with \code{Date} plus the union of all symbol columns, restricted to common dates.
#' @export
#' @examples
#' days <- as.Date("2024-01-02") + 0:3
#' first <- data.frame(Date = days[1:3], A = c(100, 102, 101))
#' second <- data.frame(Date = days[2:4], B = c(50, 51, 53))
#' # Keep the dates on which both prices are available.
#' join_panels(list(first, second))
join_panels <- function(panels) {
  stopifnot(is.list(panels), length(panels) >= 1)
  as_dt <- function(x) { if (data.table::is.data.table(x)) x else data.table::as.data.table(x) }
  clean_one <- function(dt) {
    dt <- as_dt(dt)
    if (!"Date" %in% names(dt)) stop("Each panel must have a 'Date' column")
    dups <- setdiff(names(dt)[duplicated(names(dt))], "Date")
    if (length(dups)) dt <- dt[, !dups, with = FALSE]
    dt
  }
  L <- lapply(panels, clean_one)
  out <- Reduce(function(a,b) merge(a, b, by = "Date", all = FALSE), L)
  data.table::setorderv(out, "Date")
  out
}

#' Lag each symbol column by k steps
#'
#' Given a wide panel with a `Date` column followed by symbol columns, returns
#' the same shape with each symbol column lagged by `k` periods. The `Date`
#' column is preserved; leading values introduced by the lag are `NA_real_`.
#'
#' @param df Wide table with a strictly increasing `Date` column of class
#'   `Date` followed by symbol columns. Missing and duplicate dates are invalid.
#' @param k Number of observations to lag. Zero returns the original values.
#'
#' @return A `data.table` with the same columns as `df`, lagged by `k`.
#' @export
#' @examples
#' x <- data.frame(Date = as.Date("2020-01-01") + 0:2, A = 1:3, B = 11:13)
#' panel_lag(x, 1L)
panel_lag <- function(df, k = 1L) {
  dt <- if (data.table::is.data.table(df)) data.table::copy(df) else data.table::as.data.table(df)
  if (!"Date" %in% names(dt)) stop("'df' must have a Date column")
  .pt_check_dates(dt[["Date"]], "Lagged panel")
  syms <- setdiff(names(dt), "Date")
  k <- .pt_integer(k, "k")
  if (k == 0L) return(dt)
  n <- nrow(dt)
  k <- min(k, n)
  for (nm in syms) {
    x <- dt[[nm]]
    if (is.factor(x)) x <- as.numeric(x)
    dt[[nm]] <- c(rep(NA_real_, k), head(as.numeric(x), n - k))
  }
  dt
}


#' Make future-return labels aligned to the decision date
#'
#' Compute forward returns over a fixed horizon and align them to the decision date.
#'
#' @details
#' For each date \eqn{t}, the label is computed from prices at \eqn{t} and \eqn{t + h}.
#' \itemize{
#'   \item \code{type = "simple"}: \eqn{p_{t+h}/p_t - 1}
#'   \item \code{type = "log"}: \eqn{\log(p_{t+h}) - \log(p_t)}
#'   \item \code{type = "sign"}: \code{sign(simple return)}
#' }
#' Trailing dates that do not have \code{horizon} steps ahead are set to \code{NA}.
#'
#' @param prices Wide price panel (\code{Date} + symbols).
#' @param horizon Integer \code{>= 1}, number of forward steps for the label.
#' @param type Character, one of \code{"log"}, \code{"simple"}, \code{"sign"}.
#'
#' @return A \code{data.table} with \code{Date} + symbols containing the labels.
#' @export
#' @examples
#' prices <- data.frame(Date = as.Date("2024-01-02") + 0:2,
#'                      A = c(100, 105, 103), B = c(50, 49, 51))
#' # The first row shows tomorrow's return. The last is still unknown.
#' make_labels(prices, horizon = 1, type = "simple")
make_labels <- function(prices, horizon = 4L, type = c("log","simple","sign")) {
  type <- match.arg(type)
  horizon <- .pt_integer(horizon, "horizon", 1L)
  dt <- data.table::as.data.table(data.table::copy(prices))
  .pt_check_dates(dt$Date, "prices")
  syms <- setdiff(names(dt), "Date")
  n <- nrow(dt)
  out <- data.table::data.table(Date = dt$Date)
  end <- rep(as.Date(NA), n)
  if (horizon < n) end[seq_len(n - horizon)] <- dt$Date[seq.int(horizon + 1L, n)]
  for (nm in syms) {
    p <- as.numeric(dt[[nm]])
    fwd <- data.table::shift(p, n = horizon, type = "lead")
    lab <- switch(type, log = log(fwd) - log(p), simple = fwd / p - 1,
                  sign = as.numeric((fwd / p - 1) > 0))
    lab[!is.finite(lab)] <- NA_real_
    out[[nm]] <- lab
  }
  attr(out, "label_end_dates") <- data.frame(Date = dt$Date, LabelEnd = end)
  attr(out, "label_horizon") <- horizon
  out
}


#' Quick leakage guard: date alignment & NA expectations
#'
#' @param features Wide feature panel with a `Date` column.
#' @param labels   Wide label panel (same `Date` index / symbols as features).
#' @param verbose  If TRUE, prints diagnostic messages.
#'
#' @return TRUE/FALSE (invisible), with messages if `verbose = TRUE`.
#' @export
#' @examples
#' data("sample_prices_weekly")
#' prices <- as.data.frame(sample_prices_weekly)[1:40, 1:5]
#' momentum <- calc_momentum(prices, lookback = 4)
#' features <- panel_lag(momentum, k = 1)
#' labels <- make_labels(prices, horizon = 1)
#' # Check alignment and missing values at the edges. Also verify when
#' # each input was actually available to the strategy.
#' validate_no_leakage(features, labels)
validate_no_leakage <- function(features, labels, verbose = TRUE) {
  fx <- if (data.table::is.data.table(features)) features else data.table::as.data.table(features)
  ly <- if (data.table::is.data.table(labels))   labels   else data.table::as.data.table(labels)
  if (!.pt_same_dates(fx$Date, ly$Date)) {
    if (verbose) message("Date misalignment between features and labels")
    return(FALSE)
  }
  syms <- intersect(setdiff(names(fx), "Date"), setdiff(names(ly), "Date"))
  ok <- TRUE; msgs <- character()
  # Tail of labels should have NAs (future unknown)
  tail_rows <- max(1L, nrow(ly) - 3L):nrow(ly)
  tail_all_na <- all(colSums(is.na(ly[tail_rows, ..syms])) > 0)
  if (!tail_all_na) { ok <- FALSE; msgs <- c(msgs, "Labels tail not NA (horizon?)") }
  # Features should have at least 1-period NA head if you lagged
  head_rows <- 1L:min(5L, nrow(fx))
  head_has_na <- any(colSums(is.na(fx[head_rows, ..syms])) > 0)
  if (!head_has_na) { ok <- FALSE; msgs <- c(msgs, "Features head has no NA (did you panel_lag()?)") }
  if (verbose && length(msgs)) message(paste(msgs, collapse = " | "))
  ok
}

.roll_align_common <- function(panels) {
  stopifnot(is.list(panels), length(panels) >= 1)

  coerce_dt <- function(x) {
    dx <- if (data.table::is.data.table(x)) data.table::copy(x) else data.table::as.data.table(x)
    nm <- names(dx)
    if (!("Date" %in% nm)) {
      cand <- which(tolower(nm) == "date")
      if (!length(cand)) cand <- 1L
      data.table::setnames(dx, cand[1L], "Date")
    }
    if (!inherits(dx[["Date"]], "Date")) {
      if (is.numeric(dx[["Date"]])) dx[, Date := as.Date(Date, origin = "1970-01-01")] else dx[, Date := as.Date(Date)]
    }
    data.table::setorderv(dx, "Date")
    .pt_check_dates(dx$Date, "ML panel")
    dx
  }

  L <- lapply(panels, coerce_dt)

  symsets <- lapply(L, function(d) setdiff(names(d), "Date"))
  syms <- Reduce(intersect, symsets)
  if (!length(syms)) stop("No common symbol columns across panels.")

  dates <- Reduce(function(a, b) unique(a[a %in% b]), lapply(L, function(d) d[["Date"]]))
  if (!length(dates)) stop("No common dates across panels.")

  L2 <- lapply(L, function(z) {
    z <- z[z[["Date"]] %in% dates]
    z <- z[, c("Date", syms), with = FALSE]
    data.table::setorderv(z, "Date")
    z
  })

  list(panels = L2, dates = dates, symbols = syms)
}


#' Rolling fit/predict for tabular features (pooled / per-symbol / per-group)
#'
#' @param features_list list of wide panels (each: `Date` + symbols).
#' @param label wide panel of future returns (same symbol set as features).
#' @param fit_fn function `(X, y) -> model` trained on in-sample stacked rows.
#' @param predict_fn function `(model, Xnew) -> numeric` scores.
#' @param is_periods,oos_periods,step ints; in-sample length, out-of-sample length,
#'   and step size for the rolling window.
#' @param group one of `"pooled"`, `"per_symbol"`, `"per_group"`.
#' @param group_map optional `data.frame(Symbol, Group)` if `group = "per_group"`.
#' @param na_action `"omit"` or `"zero"` for feature NA handling.
#' @return wide panel of scores: `Date + symbols`.
#' @export
#' @examples
#' \donttest{
#' data(sample_prices_weekly); data(sample_prices_daily)
#' mom <- panel_lag(calc_momentum(sample_prices_weekly, 12), 1)
#' vol <- panel_lag(align_to_timeframe(
#'   calc_rolling_volatility(sample_prices_daily, 20),
#'   sample_prices_weekly$Date, "forward_fill"), 1)
#' Y <- make_labels(sample_prices_weekly, horizon = 4, type = "log")
#' fit_lm  <- function(X,y){ Xc <- cbind(1,X); list(coef=stats::lm.fit(Xc,y)$coefficients) }
#' pred_lm <- function(m,X){ as.numeric(cbind(1,X) %*% m$coef) }
#' S <- roll_fit_predict(list(mom=mom, vol=vol), Y, fit_lm, pred_lm, 52, 4, 4)
#' tail(as.data.frame(S)[1:4], 4)
#' }
#' @param label_horizon Optional nonnegative horizon on the original label grid.
#'   By default, use endpoint dates attached by make_labels(). Custom tabular
#'   labels require an explicit horizon; zero asserts contemporaneous targets.
roll_fit_predict <- function(features_list, label, fit_fn, predict_fn,
                             is_periods = 156L, oos_periods = 4L, step = 4L,
                             group = c("pooled","per_symbol","per_group"),
                             group_map = NULL,
                             na_action = c("omit","zero"), label_horizon = NULL) {
  endpoints <- .pt_label_end_dates(label, label_horizon)
  is_periods <- .pt_integer(is_periods, "is_periods", 1L)
  oos_periods <- .pt_integer(oos_periods, "oos_periods", 1L)
  step <- .pt_integer(step, "step", 1L)

  if (data.table::is.data.table(features_list)) features_list <- list(features_list)
  group <- match.arg(group)
  na_action <- match.arg(na_action)
  stopifnot(is.list(features_list), length(features_list) >= 1)

  aligned <- .roll_align_common(c(features_list, list(label)))
  dates   <- aligned$dates
  syms    <- aligned$symbols
  p       <- length(features_list)

  L <- aligned$panels
  lab <- L[[length(L)]]
  feats <- L[seq_len(length(L) - 1L)]

  if (group == "per_group") {
    if (is.null(group_map)) stop("group_map is required when group='per_group'")
    group_map <- .pt_model_groups(syms, group_map)
    sym2grp <- setNames(group_map$Group, group_map$Symbol)
  }

  n <- length(dates)
  S <- data.table::data.table(Date = dates)
  for (nm in syms) S[[nm]] <- NA_real_

  get_x <- function(t, nm) {
    v <- numeric(p)
    for (j in seq_len(p)) v[j] <- as.numeric(feats[[j]][[nm]][t])
    if (any(!is.finite(v))) {
      if (na_action == "omit") return(NULL)
      if (na_action == "zero") v[!is.finite(v)] <- 0
    }
    v
  }

  i <- 1L
  while (TRUE) {
    is_start <- i
    is_end   <- i + is_periods - 1L
    oos_end  <- is_end + oos_periods
    if (oos_end > n) break

    if (group == "pooled") {
      Xis <- NULL; yis <- NULL
      for (t in .pt_mature_rows(dates, endpoints, is_start, is_end)) {
        for (nm in syms) {
          v <- get_x(t, nm)
          y <- as.numeric(lab[[nm]][t])
          if (!is.null(v) && is.finite(y)) {
            Xis <- if (is.null(Xis)) matrix(v, nrow = 1L) else rbind(Xis, v)
            yis <- c(yis, y)
          }
        }
      }
      model <- if (!is.null(Xis) && length(yis)) fit_fn(Xis, yis) else NULL

    } else if (group == "per_symbol") {
      model <- vector("list", length(syms)); names(model) <- syms
      for (nm in syms) {
        Xis <- NULL; yis <- NULL
        for (t in .pt_mature_rows(dates, endpoints, is_start, is_end)) {
          v <- get_x(t, nm); y <- as.numeric(lab[[nm]][t])
          if (!is.null(v) && is.finite(y)) {
            Xis <- if (is.null(Xis)) matrix(v, nrow = 1L) else rbind(Xis, v)
            yis <- c(yis, y)
          }
        }
        if (!is.null(Xis) && length(yis)) model[[nm]] <- fit_fn(Xis, yis)
      }

    } else { # per_group
      groups <- unique(group_map$Group)
      model <- vector("list", length(groups)); names(model) <- groups
      for (g in groups) {
        sy_g <- intersect(syms, group_map$Symbol[group_map$Group == g])
        if (!length(sy_g)) next
        Xis <- NULL; yis <- NULL
        for (t in .pt_mature_rows(dates, endpoints, is_start, is_end)) {
          for (nm in sy_g) {
            v <- get_x(t, nm); y <- as.numeric(lab[[nm]][t])
            if (!is.null(v) && is.finite(y)) {
              Xis <- if (is.null(Xis)) matrix(v, nrow = 1L) else rbind(Xis, v)
              yis <- c(yis, y)
            }
          }
        }
        if (!is.null(Xis) && length(yis)) model[[g]] <- fit_fn(Xis, yis)
      }
    }

    for (t in (is_end + 1L):oos_end) {
      for (nm in syms) {
        v <- get_x(t, nm); if (is.null(v)) next
        sc <- NA_real_
        if (group == "pooled") {
          if (!is.null(model)) sc <- as.numeric(predict_fn(model, matrix(v, nrow = 1L)))
        } else if (group == "per_symbol") {
          m <- model[[nm]]; if (!is.null(m)) sc <- as.numeric(predict_fn(m, matrix(v, nrow = 1L)))
        } else {
          g <- sym2grp[[nm]]; m <- model[[g]]
          if (!is.null(m)) sc <- as.numeric(predict_fn(m, matrix(v, nrow = 1L)))
        }
        S[[nm]][t] <- sc
      }
    }
    i <- i + step
  }
  S
}



# Keep ties together. A constant cross-section has no rank preference.
.pt_unit_ranks <- function(ranks) {
  bounds <- range(ranks)
  if (bounds[1L] == bounds[2L]) return(rep(.5, length(ranks)))
  (ranks - bounds[1L]) / diff(bounds)
}

# ---- Score transforms -------------------------------------------------------
#' Per-date score transform (z-score or rank)
#' @param scores wide panel `Date + symbols`.
#' @param method `"zscore"` or `"rank"`.
#' @param per_date logical; currently must be TRUE.
#' @param robust logical; robust z-score via median/MAD.
#' @return Numeric score panel. Ranks run from zero to one. If all valid
#'   scores tie or only one is available, the normalized rank is 0.5.
#' @export
#' @examples
#' scores <- data.frame(Date = as.Date("2024-01-05"),
#'                      A = 0.08, B = 0.02, C = 0.05, D = -0.01)
#' # Express each stock's position on a scale from zero to one.
#' ranks <- transform_scores(scores, method = "rank")
#' print(ranks)
transform_scores <- function(scores, method = c("zscore","rank"), per_date = TRUE, robust = FALSE) {
  method <- match.arg(method)
  S <- if (data.table::is.data.table(scores)) data.table::copy(scores) else data.table::as.data.table(scores)
  syms <- setdiff(names(S), "Date")
  stopifnot(per_date)
  for (nm in syms) S[[nm]] <- as.numeric(S[[nm]])
  for (r in seq_len(nrow(S))) {
    v <- as.numeric(S[r, ..syms]); ok <- is.finite(v)
    if (!any(ok)) next
    if (method == "zscore") {
      if (isTRUE(robust)) {
        m <- stats::median(v[ok]); s <- stats::mad(v[ok], constant = 1.4826)
      } else {
        m <- mean(v[ok]); s <- stats::sd(v[ok])
      }
      if (!is.finite(s) || s == 0) { v[ok] <- 0 } else { v[ok] <- (v[ok] - m)/s }
    } else {
      rk <- rank(v[ok], ties.method = "average")
      v[ok] <- .pt_unit_ranks(rk)
    }
    data.table::set(S, i = r, j = syms, value = as.list(v))
  }
  S
}

# Explicit ranker
rank_scores <- function(scores, ties = c("average","first","min","max"), normalize = TRUE) {
  ties <- match.arg(ties)
  S <- if (data.table::is.data.table(scores)) data.table::copy(scores) else data.table::as.data.table(scores)
  syms <- setdiff(names(S), "Date")
  for (nm in syms) S[[nm]] <- as.numeric(S[[nm]])
  for (r in seq_len(nrow(S))) {
    v <- as.numeric(S[r, ..syms]); ok <- is.finite(v)
    if (!any(ok)) next
    rk <- rank(v[ok], ties.method = ties)
    if (normalize) rk <- .pt_unit_ranks(rk)
    v[ok] <- rk
    data.table::set(S, i = r, j = syms, value = as.list(v))
  }
  S
}


#' Select top-K scores per date
#' @param scores score panel.
#' @param k Non-negative integer rank cutoff. Only finite scores compete.
#' @param ties How [base::rank()] handles equal scores. The default `"first"`
#'   favours the earlier column. With `"last"` the later column wins.
#'   With `"average"`, `"min"` or `"max"`, keep all tied stocks whose
#'   shared rank is at most `k`. This can select more or fewer than `k`.
#'   Use `"random"` to break ties at random.
#' @return logical mask panel (`Date + symbols`) marking selected names.
#' @export
#' @examples
#' scores <- data.frame(Date = as.Date("2024-01-05"),
#'                      A = 0.08, B = 0.02, C = 0.05, D = -0.01)
#' leaders <- select_top_k_scores(scores, k = 2)
#' leaders
select_top_k_scores <- function(scores, k, ties = "first") {
  k <- .pt_integer(k, "k")
  ties <- match.arg(ties, c("first", "last", "average", "min", "max", "random"))
  S <- if (data.table::is.data.table(scores)) data.table::copy(scores) else data.table::as.data.table(scores)
  syms <- setdiff(names(S), "Date")
  out <- data.table::data.table(Date = S$Date)
  for (nm in syms) out[[nm]] <- logical(nrow(S))
  for (r in seq_len(nrow(S))) {
    v <- as.numeric(S[r, ..syms]); ok <- which(is.finite(v))
    if (!length(ok) || k == 0L) next
    keep_idx <- ok[rank(-v[ok], ties.method = ties) <= k]
    for (j in keep_idx) out[[ syms[j] ]][r] <- TRUE
  }
  out
}

#' Map scores to portfolio weights
#' @param method `"softmax"`, `"rank"`, `"linear"`, `"equal"`.
#' @param temperature softmax temperature (higher=flatter).
#' @param floor non-negative number added before normalization.
#' @param scores Wide score panel (Date + symbols).
#' @return weight panel (`Date + symbols`) with non-negative rows summing to 1
#'   over active dates.
#' @export
#' @examples
#' # Supply the scores directly. All finite scores enter the ranking,
#' # including zero and negative values. Use NA to omit a stock.
#' scores <- data.frame(Date = as.Date("2024-01-05"),
#'                      A = 0.10, B = 0, C = -0.02, D = NA_real_)
#' weight_from_scores(scores, method = "rank")
weight_from_scores <- function(scores, method = c("softmax","rank","linear","equal"),
                               temperature = 10, floor = 0) {
  method <- match.arg(method)
  S <- if (data.table::is.data.table(scores)) data.table::copy(scores) else data.table::as.data.table(scores)
  syms <- setdiff(names(S), "Date")
  W <- data.table::data.table(Date = S$Date)
  for (nm in syms) W[[nm]] <- 0
  for (r in seq_len(nrow(S))) {
    v <- as.numeric(S[r, ..syms]); sel <- is.finite(v)
    if (!any(sel)) next
    if (method == "equal") {
      w <- rep(1, sum(sel))
    } else if (method == "softmax") {
      x <- v[sel]
      x <- x / ifelse(temperature > 0, temperature, 1)
      x <- x - max(x)
      ex <- exp(x)
      w <- ex
    } else if (method == "rank") {
      rk <- rank(v[sel], ties.method = "average")
      w <- rk
    } else { # linear
      x <- pmax(v[sel], 0)
      if (!any(x > 0)) { w <- rep(1, length(x)) } else { w <- x }
    }
    w <- w + floor
    w <- w / sum(w)
    idx <- which(sel)
    for (j in seq_along(idx)) W[[ syms[idx[j]] ]][r] <- w[j]
  }
  W
}

# Post-weight exposure caps (per symbol and/or per group)


#' Filter a wide metric panel by a threshold
#' @param metric_df Wide Date plus numeric asset metric panel.
#' @param op `"below"` and `"above"` are strict. `"between"` includes both bounds.
#' @param threshold Primary threshold; lower bound for between.
#' @param threshold2 Upper bound for between.
#' @param min_qualified Minimum number of stocks per date, limited to those
#'   with finite values. The default of zero keeps only stocks that pass.
#'   A positive minimum can add stocks outside the threshold. Fill any
#'   shortfall with the nearest values, breaking ties in column order.
#' @return Wide Date plus logical selection panel.
#' @export
#' @examples
#' # Select stocks with volatility below 20% on each date.
#' volatility <- data.frame(Date = as.Date("2024-01-04") + 0:1,
#'                          A = c(0.12, 0.22), B = c(0.25, 0.18))
#' eligible <- filter_by_metric(volatility, op = "below", threshold = 0.20)
#' print(eligible)
#'
#' # On a single date, split the investment equally between A and C.
#' today <- data.frame(Date = as.Date("2024-01-05"),
#'                     A = 0.12, B = 0.25, C = 0.18)
#' selected <- filter_by_metric(today, op = "below", threshold = 0.20)
#' weight_equally(selected)
filter_by_metric <- function(metric_df, op = c("below","above","between"),
                             threshold, threshold2 = NULL, min_qualified = 0L) {
  op <- match.arg(op)
  min_qualified <- .pt_integer(min_qualified, "min_qualified")
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold))
    stop("threshold must be a single numeric value.", call. = FALSE)
  if (op == "between" && (!is.numeric(threshold2) || length(threshold2) != 1L ||
                          is.na(threshold2) || threshold2 < threshold))
    stop("For 'between', supply threshold2 greater than or equal to threshold.", call. = FALSE)
  M <- if (data.table::is.data.table(metric_df)) data.table::copy(metric_df) else data.table::as.data.table(metric_df)
  syms <- setdiff(names(M), "Date")
  out <- data.table::data.table(Date = M$Date)
  # In-place writes need a separate vector per stock, even for one date.
  for (nm in syms) out[[nm]] <- logical(nrow(M))
  for (r in seq_len(nrow(M))) {
    v <- as.numeric(M[r, ..syms]); ok <- is.finite(v)
    if (!any(ok)) next
    keep <- switch(op,
                   below   = ok & (v < threshold),
                   above   = ok & (v > threshold),
                   between = ok & (v >= threshold & v <= threshold2)
    )
    shortfall <- min_qualified - sum(keep)
    if (shortfall > 0L) {
      candidates <- which(ok & !keep)
      x <- v[candidates]
      priority <- switch(op, below = x, above = -x,
                         between = pmax(threshold - x, x - threshold2))
      keep[candidates[head(order(priority), shortfall)]] <- TRUE
    }
    data.table::set(out, i = r, j = syms, value = as.list(keep))
  }
  out
}




#' Combine multiple score panels (mean / weighted / rank-average / trimmed)
#'
#' Combine several wide score panels (`Date` + symbols) into a single panel
#' by applying one of several aggregation methods.
#'
#' @details
#' \itemize{
#'   \item \code{method = "mean"}: simple column-wise mean across panels.
#'   \item \code{method = "weighted"}: weighted mean. Zero-weight panels are excluded before alignment.
#'   \item \code{method = "rank_avg"}: average of within-date normalized ranks. A constant panel receives rank 0.5.
#'   \item \code{method = "trimmed_mean"}: mean with \code{trim} fraction removed at both tails.
#' }
#'
#' @param scores_list List of wide score panels to combine (each has columns \code{Date} + symbols).
#' @param method Character, one of \code{"mean"}, \code{"weighted"}, \code{"rank_avg"}, \code{"trimmed_mean"}.
#' @param weights Optional numeric vector of length equal to \code{length(scores_list)}; used only when \code{method = "weighted"}.
#' @param trim Numeric in \code{[0, 0.5)}; fraction to trim from each tail for \code{method = "trimmed_mean"}.
#'
#' @return A \code{data.table} with columns \code{Date} + symbols, containing the combined scores.
#' @export
#' @examples
#' day <- as.Date("2024-01-05")
#' momentum <- data.frame(Date = day, A = 0.9, B = 0.3)
#' quality <- data.frame(Date = day, A = 0.4, B = 0.8)
#' # Give momentum twice as much influence as quality.
#' blend <- combine_scores(list(momentum, quality), method = "weighted",
#'                         weights = c(2, 1))
#' print(blend)
combine_scores <- function(scores_list,
                           method = c("mean","weighted","rank_avg","trimmed_mean"),
                           weights = NULL, trim = 0.1) {
  method <- match.arg(method)
  stopifnot(is.list(scores_list), length(scores_list) >= 1)

  if (method == "weighted") {
    if (!is.numeric(weights) || length(weights) != length(scores_list) ||
        any(!is.finite(weights)) || !is.finite(sum(weights)) || sum(weights) == 0)
      stop("Supply one finite weight per panel with nonzero total.")
    scores_list <- scores_list[weights != 0]
    weights <- weights[weights != 0]
  }
  aligned <- .roll_align_common(scores_list)
  L <- aligned$panels
  dates <- aligned$dates
  syms  <- aligned$symbols

  out <- data.table::data.table(Date = dates)
  for (nm in syms) out[[nm]] <- rep(NA_real_, length(dates))

  K <- length(L)
  if (method == "weighted") {
    if (is.null(weights)) stop("weights required for method='weighted'")
    if (length(weights) != K) stop("weights length must equal number of score panels")
    weights <- weights / sum(weights)
  }

  for (r in seq_along(dates)) {
    mats <- lapply(L, function(z) as.numeric(z[r, ..syms]))
    M <- do.call(rbind, mats)   # K x Nsym

    if (method == "mean") {
      v <- colMeans(M, na.rm = TRUE)

    } else if (method == "weighted") {
      v <- as.numeric(c(weights %*% M))

    } else if (method == "rank_avg") {
      R <- matrix(NA_real_, nrow = K, ncol = length(syms))
      for (k in seq_len(K)) {
        x  <- M[k, ]
        ok <- is.finite(x)
        if (!any(ok)) next
        rk <- rank(x[ok], ties.method = "average")
        z  <- rep(NA_real_, length(x))
        z[ok] <- .pt_unit_ranks(rk)
        R[k, ] <- z
      }
      v <- colMeans(R, na.rm = TRUE)

    } else { # trimmed_mean
      v <- apply(M, 2L, function(col) {
        x <- col[is.finite(col)]
        if (!length(x)) return(NA_real_)
        base::mean(x, trim = trim, na.rm = TRUE)
      })
    }

    v[is.nan(v)] <- NA_real_
    data.table::set(out, i = r, j = syms, value = as.list(v))
  }

  out
}

#


#' Validate a symbol-to-group mapping
#'
#' Normalizes and checks a symbol → group mapping for a given set of symbols.
#' Supply a table with columns `Symbol` and `Group`.
#' Errors if any requested symbol is missing or mapped more than once.
#'
#' @param symbols Character vector of symbols to validate/keep.
#' @param group_map Table with columns Symbol and Group, one row per symbol.
#'
#' @return A two-column `data.frame` with columns `Symbol` and `Group`
#'   (one row per symbol), sorted by `Symbol`.
#' @export
#' @examples
#' validate_group_map(
#'   c("A","B"),
#'   data.frame(Symbol = c("A","B"), Group = c("G1","G1"))
#' )
validate_group_map <- function(symbols, group_map) {
  if (is.null(group_map)) stop("group_map is NULL")
  GM <- if (data.table::is.data.table(group_map)) data.table::copy(group_map) else data.table::as.data.table(group_map)
  if (!all(c("Symbol","Group") %in% names(GM))) stop("group_map must have columns: Symbol, Group")
  GM <- GM[Symbol %in% symbols]
  if (anyDuplicated(GM$Symbol)) stop("group_map must map each symbol to exactly one group")
  missing <- setdiff(symbols, GM$Symbol)
  if (length(missing)) stop("group_map missing symbols: ", paste(missing, collapse = ", "))
  data.table::set(GM, j = "Group", value = as.character(GM$Group))
  if (anyNA(GM$Group) || any(!nzchar(trimws(GM$Group))))
    stop("group_map requires a nonempty group for every symbol.")
  data.table::setorder(GM, Symbol)
  GM
}



# Fit groups in the supplied order, using labels even when Group is a factor.
.pt_model_groups <- function(symbols, group_map) {
  groups <- validate_group_map(symbols, group_map)
  groups[order(match(groups$Symbol, group_map$Symbol))]
}

#' Demo sector (group) map for examples/tests
#'
#' @param symbols character vector of tickers.
#' @param n_groups integer number of groups to assign (cycled).
#' @return A data.table with columns `Symbol` and `Group` (title-case), for demo use.
#'
#' @examples
#' data(sample_prices_weekly)
#' syms <- names(sample_prices_weekly)[-1]
#' gdf  <- demo_sector_map(syms, n_groups = 3L)  # columns: Symbol, Group
#' print(gdf)
#'
#' # Use with cap_exposure(): convert to a named vector (names = symbols)
#' gmap <- stats::setNames(gdf$Group, gdf$Symbol)
#'
#' mom12 <- calc_momentum(sample_prices_weekly, 12)
#' sel10 <- filter_top_n(mom12, 10)
#' w_eq  <- weight_equally(sel10)
#'
#' w_cap <- cap_exposure(
#'   weights          = w_eq,
#'   max_per_symbol   = 0.10,
#'   group_map        = gmap,     # <- named vector, OK for current cap_exposure()
#'   max_per_group    = 0.45,
#'   renormalize_down = TRUE
#' )
#' tail(w_cap, 2)
#'
#' @export
demo_sector_map <- function(symbols, n_groups = 2L) {
  groups <- paste0("G", seq_len(n_groups))
  data.table::data.table(Symbol = symbols, Group = groups[(seq_along(symbols) - 1L) %% n_groups + 1L])
}



scores_to_weights <- function(scores,
                              top_k = NULL,
                              group_map = NULL,
                              max_per_group = NULL,
                              transform = c("none","zscore","rank"),
                              weighting = c("softmax","equal","rank","linear"),
                              temperature = 10, floor = 0,
                              caps = list(max_per_symbol = 0.10)) {
  transform  <- match.arg(transform)
  weighting  <- match.arg(weighting)
  S <- if (data.table::is.data.table(scores)) data.table::copy(scores) else data.table::as.data.table(scores)

  if (transform == "zscore") S <- transform_scores(S, "zscore")
  if (transform == "rank")   S <- transform_scores(S, "rank")

  syms <- setdiff(names(S), "Date")

  if (!is.null(top_k)) {
    if (!is.null(max_per_group)) {
      group_map <- validate_group_map(syms, group_map)
      mask <- select_top_k_scores_by_group(S, k = top_k, group_map = group_map, max_per_group = max_per_group)
    } else {
      mask <- select_top_k_scores(S, k = top_k)
    }
    Ssel <- data.table::copy(S)
    for (nm in syms) Ssel[[nm]][!mask[[nm]]] <- NA_real_
  } else {
    Ssel <- S
  }

  W0 <- weight_from_scores(Ssel, method = weighting, temperature = temperature, floor = floor)
  cap_exposure(W0, caps = caps, group_map = group_map)
}

#' One-call backtest wrapper (tabular features)
#'
#' @inheritParams roll_fit_predict
#' @param schedule list with elements `is`, `oos`, `step`.
#' @param transform `"none"`, `"zscore"`, `"rank"` for per-date score transform.
#' @param selection List with top_k (total stocks) and optional
#'   max_per_group (a count of stocks per group).
#' @param weighting list: `method`, `temperature`, `floor`.
#' @param caps List of final weight limits as fractions. A group limit
#'   requires a complete `group_map`, including for pooled models.
#'   Specifying only `max_per_group` retains a 10% limit per symbol.
#'   For a 40% group limit without a tighter individual limit, use
#'   `caps = list(max_per_symbol = 1, max_per_group = 0.40)`.
#' @param prices price panel used by the backtester (`Date` + symbols).
#' @param initial_capital starting capital.
#' @param name string for the backtest result.
#' @param labels Wide label panel (Date + symbols).
#' @param turnover Reserved, must be NULL. Non-NULL requests are rejected because no turnover constraint is implemented.
#' @details
#' The backtest reports gross returns. This wrapper has no `cost_bps` argument.
#' [pt_collect_results()] uses executed turnover by default.
#' Request turnover_method = "legacy_target" for the historical proxy.
#' @return list: `scores`, `mask`, `weights`, `backtest`.
#' @export
#' @examples
#' \donttest{
#' data(sample_prices_weekly); data(sample_prices_daily)
#' mom <- panel_lag(calc_momentum(sample_prices_weekly, 12), 1)
#' vol <- panel_lag(align_to_timeframe(
#'   calc_rolling_volatility(sample_prices_daily, 20),
#'   sample_prices_weekly$Date, "forward_fill"), 1)
#' Y <- make_labels(sample_prices_weekly, 4, "log")
#' fit_lm  <- function(X,y){ Xc <- cbind(1,X); list(coef=stats::lm.fit(Xc,y)$coefficients) }
#' pred_lm <- function(m,X){ as.numeric(cbind(1,X) %*% m$coef) }
#' res <- ml_backtest(list(mom=mom, vol=vol), Y, fit_lm, pred_lm,
#'                    schedule = list(is=52,oos=4,step=4),
#'                    transform = "zscore",
#'                    selection = list(top_k=10),
#'                    weighting = list(method="softmax", temperature=12),
#'                    caps = list(max_per_symbol=0.10),
#'                    prices = sample_prices_weekly, initial_capital = 1e5)
#' res$backtest
#' }
#' @param label_horizon Optional nonnegative horizon on the original label grid.
#'   By default, use endpoint dates attached by make_labels(). Custom tabular
#'   labels require an explicit horizon; zero asserts contemporaneous targets.
ml_backtest <- function(features_list,
                        labels,
                        fit_fn, predict_fn,
                        schedule        = list(is = 156L, oos = 4L, step = 4L),
                        group           = c("pooled","per_symbol","per_group"),
                        transform       = c("none","zscore","rank"),
                        selection       = list(top_k = 15L, max_per_group = NULL),
                        group_map       = NULL,
                        weighting       = list(method = "softmax", temperature = 12, floor = 0),
                        caps            = list(max_per_symbol = 0.10, max_per_group = NULL),
                        turnover        = NULL,
                        prices,
                        initial_capital = 1e5,
                        name            = "ML backtest", label_horizon = NULL) {
  endpoints <- .pt_label_end_dates(labels, label_horizon)
  if (!is.null(turnover)) stop("turnover is not implemented; omit it rather than assuming a trading constraint.", call. = FALSE)


  
  group     <- match.arg(group)
  transform <- match.arg(transform)

  as_dt_sorted <- function(x) {
    dx <- if (data.table::is.data.table(x)) data.table::copy(x) else data.table::as.data.table(x)
    if (!"Date" %in% names(dx)) stop("Panel missing 'Date' column")
    if (!inherits(dx$Date, "Date")) dx[, Date := as.Date(Date)]
    data.table::setorderv(dx, "Date")
    .pt_check_dates(dx$Date, "ML panel")
    dx
  }
  F_list <- lapply(features_list, as_dt_sorted)
  Lbl    <- as_dt_sorted(labels)
  Px     <- as_dt_sorted(prices)

  # Align across features + labels
  aligned <- .roll_align_common(c(F_list, list(Lbl)))
  L       <- aligned$panels
  dates   <- aligned$dates
  syms    <- aligned$symbols
  lab     <- L[[length(L)]]
  attr(lab, "label_end_dates") <- endpoints
  feats   <- L[seq_len(length(L) - 1L)]

  # Rolling fit/predict ONCE with all features
  S <- roll_fit_predict(
    features_list = feats,
    label         = lab,
    fit_fn        = fit_fn,
    predict_fn    = predict_fn,
    is_periods    = schedule$is,
    oos_periods   = schedule$oos,
    step          = schedule$step,
    group         = group,
    group_map     = group_map
  )

  # Optional transform
  if (transform != "none") S <- transform_scores(S, method = transform)

  # Selection (with optional per-group cap)
  mask <- if (!is.null(selection$max_per_group)) {
    select_top_k_scores_by_group(S,
                                 k             = selection$top_k %||% 15L,
                                 group_map     = group_map,
                                 max_per_group = selection$max_per_group)
  } else {
    select_top_k_scores(S, k = selection$top_k %||% 15L)
  }

  # Mask -> weights -> caps
  Sc_sel <- data.table::copy(S)
  for (nm in syms) Sc_sel[[nm]][!mask[[nm]]] <- NA_real_

  W0 <- weight_from_scores(
    Sc_sel,
    method      = weighting$method %||% "softmax",
    temperature = weighting$temperature %||% 12,
    floor       = weighting$floor %||% 0
  )
  W <- cap_exposure(
    W0,
    caps      = list(max_per_symbol = caps$max_per_symbol %||% 0.10,
                     max_per_group  = caps$max_per_group  %||% NULL),
    group_map = group_map,
    renorm    = TRUE
  )

  # Align prices and backtest
  Px2 <- Px[Px[["Date"]] %in% dates, c("Date", syms), with = FALSE]
  BT  <- run_backtest(prices = Px2, weights = W, initial_capital = initial_capital, name = name)

  list(scores = S, mask = mask, weights = W, backtest = BT)
}

#' Select the highest scores subject to a per-group stock count
#'
#' On each date, rank all eligible stocks together. Take up to k in total,
#' skipping a stock if its group is full. Ties follow the input column order.
#'
#' @param scores Wide score panel (`Date` + symbols).
#' @param k Maximum total number of symbols selected across all groups.
#' @param group_map Table with columns Symbol and Group, one row per symbol.
#' @param max_per_group Integer cap per group (default `3L`).
#'
#' @return Logical selection panel (`Date` + symbols) where `TRUE` marks
#'         selected symbols.
#' @examples
#' set.seed(42)
#' scores <- data.frame(
#'   Date = as.Date("2020-01-01") + 0:1,
#'   A = runif(2), B = runif(2), C = runif(2), D = runif(2), E = runif(2), F = runif(2)
#' )
#' gmap <- data.frame(Symbol = c("A","B","C","D","E","F"),
#'                    Group  = c("G1","G1","G2","G2","G3","G3"))
#' sel <- select_top_k_scores_by_group(scores, k = 4, group_map = gmap, max_per_group = 2)
#' head(sel)
#' @export
select_top_k_scores_by_group <- function(scores, k, group_map, max_per_group = 3L) {
  S <- if (data.table::is.data.table(scores)) data.table::copy(scores) else data.table::as.data.table(scores)
  syms <- setdiff(names(S), "Date")

  k <- .pt_integer(k, "k", 1L)
  max_per_group <- .pt_integer(max_per_group, "max_per_group count", 0L)
  # Normalize map: returns data.frame with columns Symbol and Group
  GM <- validate_group_map(syms, group_map)
  sym2grp <- setNames(GM$Group, GM$Symbol)
  groups  <- unique(GM$Group)

  out <- data.table::data.table(Date = S$Date)
  for (nm in syms) out[[nm]] <- FALSE

  for (r in seq_len(nrow(S))) {
    v  <- as.numeric(S[r, ..syms])
    ok <- which(is.finite(v))
    if (!length(ok)) next

    ord <- ok[order(v[ok], decreasing = TRUE, method = "radix")]
    picked <- character(0)
    grp_ct <- setNames(integer(length(groups)), groups)

    for (j in ord) {
      s <- syms[j]; g <- sym2grp[[s]]
      if (is.null(g) || is.na(g)) next
      if (grp_ct[g] < max_per_group) {
        picked <- c(picked, s)
        grp_ct[g] <- grp_ct[g] + 1L
        if (length(picked) >= k) break
      }
    }
    if (length(picked)) for (s in picked) out[[s]][r] <- TRUE
  }
  out
}



# ==== Score diagnostics (robust alignment) ===================================
#' Evaluate scores vs labels (IC and hit-rate)
#' @param top_frac fraction in the top bucket for hit-rate.
#' @param method `"spearman"` or `"pearson"`.
#' @param scores Wide score panel.
#' @param labels Wide label panel aligned to scores.
#' @return data.table with `Date, IC, hit_rate`; `ICIR` on `attr(result,"ICIR")`.
#' @export
#' @examples
#' scores <- data.frame(Date = as.Date("2024-01-05"),
#'                      A = 0.08, B = 0.02, C = 0.05, D = -0.01)
#' # Did the two highest scores earn positive returns next week?
#' returns <- data.frame(Date = scores$Date,
#'                       A = 0.03, B = 0.01, C = -0.01, D = -0.02)
#' evaluate_scores(scores, returns, top_frac = 0.5)
evaluate_scores <- function(scores, labels, top_frac = 0.2, method = c("spearman","pearson")) {
  method <- match.arg(method)
  stopifnot(is.numeric(top_frac), top_frac > 0, top_frac <= 1)

  # Align by common dates & symbols
  aligned <- .roll_align_common(list(scores, labels))
  S <- aligned$panels[[1L]]
  L <- aligned$panels[[2L]]
  dates <- aligned$dates
  syms  <- aligned$symbols

  res <- data.table::data.table(Date = dates, IC = NA_real_, hit_rate = NA_real_)

  for (r in seq_along(dates)) {
    x <- as.numeric(S[r, ..syms])
    y <- as.numeric(L[r, ..syms])
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) >= 3L) {
      # Information Coefficient
      ic <- suppressWarnings(stats::cor(x[ok], y[ok], method = method))
      res$IC[r] <- if (is.finite(ic)) ic else NA_real_

      # Hit-rate of top bucket by scores
      k <- max(1L, floor(sum(ok) * top_frac))
      ord <- order(x[ok], decreasing = TRUE)
      top_idx <- which(ok)[ head(ord, k) ]
      hr <- mean(y[top_idx] > 0, na.rm = TRUE)
      res$hit_rate[r] <- if (is.finite(hr)) hr else NA_real_
    }
  }

  ic_vals <- res$IC[is.finite(res$IC)]
  ICIR <- if (length(ic_vals) >= 2L && stats::sd(ic_vals) > 0)
    base::mean(ic_vals) / stats::sd(ic_vals) else NA_real_

  attr(res, "ICIR") <- ICIR
  res
}



# ==== Research diagnostics ===================================================
#' Count finite entries per date
#' @param panel wide panel `Date + symbols`.
#' @return data.table with `Date, n_finite`.
#' @export
#' @examples
#' scores <- data.frame(Date = as.Date("2024-01-02") + 0:2,
#'                      A = c(NA, 0.1, 0.2), B = c(NA, NA, 0.3))
#' coverage_by_date(scores)
coverage_by_date <- function(panel) {
  DT <- if (data.table::is.data.table(panel)) data.table::copy(panel) else data.table::as.data.table(panel)
  syms <- setdiff(names(DT), "Date")
  cov <- apply(as.matrix(DT[, ..syms]), 1L, function(x) sum(is.finite(x)))
  data.table::data.table(Date = DT$Date, n_finite = cov)
}



#' Information Coefficient time series
#'
#' Dates identify when scores were formed. An IC based on forward returns
#' can be calculated only once those returns are observed.
#'
#' @param scores Wide score panel (Date + symbols).
#' @param labels Wide label panel aligned to scores.
#' @param method IC method ('spearman' or 'pearson').
#'
#' @return data.table with `Date` and `IC`.
#' @export
#' @examples
#' data("sample_prices_weekly")
#' prices <- as.data.frame(sample_prices_weekly)[1:40, 1:5]
#' momentum <- calc_momentum(prices, lookback = 4)
#' next_week <- make_labels(prices, horizon = 1)
#' # Compare each ranking with the returns observed one week later.
#' ic <- ic_series(momentum, next_week)
#' ic[5:10, ]
ic_series <- function(scores, labels, method = c("spearman","pearson")) {
  method <- match.arg(method)
  aligned <- .roll_align_common(list(scores, labels))
  S <- aligned$panels[[1L]]; L <- aligned$panels[[2L]]
  syms <- aligned$symbols
  IC <- rep(NA_real_, nrow(S))
  for (r in seq_len(nrow(S))) {
    x <- as.numeric(S[r, ..syms]); y <- as.numeric(L[r, ..syms])
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) >= 3L) IC[r] <- suppressWarnings(stats::cor(x[ok], y[ok], method = method))
  }
  data.table::data.table(Date = S$Date, IC = IC)
}


#' Bucketed label analysis by score rank
#' @param n_buckets number of equal-count buckets.
#' @param label_type `"log"` or `"simple"` for interpretation of labels.
#' @param scores Wide score panel (Date + symbols).
#' @param labels Wide label panel aligned to scores (Date + symbols).
#' @param n_buckets Number of equal-count buckets.
#' @param label_type Use 'log' or 'simple' label arithmetic.
#' @return data.table of per-date bucket returns; cumulative series attached
#'   as `attr(result, "cum")`. Tied scores stay together. If quantile
#'   boundaries coincide, allocation uses average ranks. Empty buckets
#'   have missing returns.
#' @export
#' @examples
#' scores <- data.frame(Date = as.Date("2024-01-05"),
#'                      A = 0.08, B = 0.02, C = 0.05, D = -0.01)
#' # Simple returns over the following week, dated by the decision.
#' returns <- data.frame(Date = scores$Date,
#'                       A = 0.03, B = 0.01, C = 0.01, D = -0.02)
#' # B1 holds the lower scores and B2 the higher scores.
#' bucket_returns(scores, returns, n_buckets = 2, label_type = "simple")
bucket_returns <- function(scores, labels, n_buckets = 10L, label_type = c("log","simple")) {
  label_type <- match.arg(label_type)
  n_buckets <- .pt_integer(n_buckets, "n_buckets", 1L)
  aligned <- .roll_align_common(list(scores, labels))
  S <- aligned$panels[[1L]]; L <- aligned$panels[[2L]]
  syms <- aligned$symbols

  out <- data.table::data.table(Date = S$Date)
  for (b in seq_len(n_buckets)) out[[paste0("B", b)]] <- NA_real_

  for (r in seq_len(nrow(S))) {
    sc <- as.numeric(S[r, ..syms])
    lb <- as.numeric(L[r, ..syms])
    ok <- is.finite(sc) & is.finite(lb)
    if (sum(ok) < n_buckets) next
    # equal-count buckets by rank
    rk <- rank(sc[ok], ties.method = "average")
    breaks <- stats::quantile(rk, probs = seq(0,1,length.out = n_buckets+1))
    qs <- if (anyDuplicated(breaks)) {
      # Equal scores share a midrank, leaving some buckets empty.
      ceiling(n_buckets * (rk - 0.5) / length(rk))
    } else {
      cut(rk, breaks = breaks, include.lowest = TRUE, labels = FALSE)
    }
    for (b in seq_len(n_buckets)) {
      idx <- which(ok)[qs == b]
      if (!length(idx)) next
      out[[paste0("B", b)]][r] <- mean(lb[idx], na.rm = TRUE)
    }
  }

  # attach cumulative series (log->exp(cumsum), simple->cumprod(1+r))
  cum <- data.table::data.table(Date = out$Date)
  for (b in seq_len(n_buckets)) {
    col <- paste0("B", b)
    rts <- out[[col]]
    if (label_type == "log") {
      cum[[col]] <- exp(cumsum(replace(rts, !is.finite(rts), 0)))
    } else {
      rts[!is.finite(rts)] <- 0
      cum[[col]] <- cumprod(1 + rts)
    }
  }
  attr(out, "cum") <- cum
  out
}

#' Rolling IC mean, standard deviation, and ICIR
#'
#' Compute rolling information coefficient (IC) statistics from a per-date IC series.
#'
#' @details
#' For each rolling window, compute the mean IC, the standard deviation of IC,
#' and the information coefficient ratio (ICIR = mean / sd). Windows with fewer
#' than two observed IC values yield \code{NA} for ICIR. At zero standard
#' deviation the ratio is undefined. Division can return `Inf`, `-Inf`
#' or `NaN`. Exclude these values when comparing windows.
#' With forward returns, the date marks the last score in each window.
#' Wait until its outcomes are observed before using the statistic.
#'
#' @param ic_dt Data frame/data.table produced by \code{\link{ic_series}} with columns \code{Date} and \code{IC}.
#' @param window Integer window length for the rolling statistics.
#'
#' @return A data.table with `Date`, `roll_mean`, `roll_sd` and `roll_ICIR`.
#' @export
#' @examples
#' weekly_ic <- data.frame(Date = as.Date("2024-01-05") + 7 * 0:4,
#'                         IC = c(0.1, 0.3, -0.1, 0.2, 0.4))
#' roll_ic_stats(weekly_ic, window = 3)
roll_ic_stats <- function(ic_dt, window = 26L) {
  stopifnot(all(c("Date","IC") %in% names(ic_dt)))
  x <- ic_dt$IC
  rm <- zoo::rollapply(x, width = window, FUN = function(z) mean(z, na.rm = TRUE), fill = NA, align = "right")
  rs <- zoo::rollapply(x, width = window, FUN = function(z) stats::sd(z, na.rm = TRUE),   fill = NA, align = "right")
  data.table::data.table(Date = ic_dt$Date, roll_mean = rm, roll_sd = rs, roll_ICIR = rm / rs)
}



# ==== Group-aware selection ===================================================



#' Rebalance calendar (rows with non-zero allocation)
#' @return data.table with `Date, row` indices where a rebalance occurred.
#' @param weights Wide weight panel (Date + symbols).
#' @export
#' @examples
#' targets <- data.frame(Date = as.Date("2024-01-02") + 0:2,
#'                       A = c(0.6, 0, 0.4), B = c(0.4, 0, 0.6))
#' # Find positive target rows. This does not inspect executed trades.
#' rebalance_calendar(targets)
rebalance_calendar <- function(weights) {
  DT <- if (data.table::is.data.table(weights)) data.table::copy(weights) else data.table::as.data.table(weights)
  syms <- setdiff(names(DT), "Date")
  idx  <- which(rowSums(as.matrix(DT[, ..syms])) > 0)
  data.table::data.table(Date = DT$Date[idx], row = idx)
}


#' Carry-forward weights between rebalances (validation helper)
#' @return weight panel with rows filled forward and each active row sum=1.
#' @param weights Wide weight panel (Date + symbols) with weights only on rebalance rows.
#' @export
#' @examples
#' targets <- data.frame(Date = as.Date("2024-01-02") + 0:2,
#'                       A = c(0.6, 0, 0.4), B = c(0.4, 0, 0.6))
#' # Repeat the previous mix when zero means no new instruction.
#' # This fills target weights. To hold shares, set the rebalance schedule.
#' # Leave an intended move to cash unfilled.
#' filled <- carry_forward_weights(targets)
#' print(filled)
carry_forward_weights <- function(weights) {
  DT <- if (data.table::is.data.table(weights)) data.table::copy(weights) else data.table::as.data.table(weights)
  syms <- setdiff(names(DT), "Date")
  for (nm in syms) DT[[nm]] <- as.numeric(DT[[nm]])
  last <- rep(0, length(syms)); names(last) <- syms
  for (r in seq_len(nrow(DT))) {
    w <- as.numeric(DT[r, ..syms])
    if (sum(w, na.rm = TRUE) > 0) {
      last <- w
    } else if (sum(last) > 0) {
      data.table::set(DT, i = r, j = syms, value = as.list(last))
    }
  }
  # normalize each active row to 1
  for (r in seq_len(nrow(DT))) {
    w <- as.numeric(DT[r, ..syms]); s <- sum(w, na.rm = TRUE)
    if (s > 0) data.table::set(DT, i = r, j = syms, value = as.list(w / s))
  }
  DT
}




# ==== RETURNS & PERFORMANCE ===================================================
#' Panel simple returns from prices
#'
#' Converts a wide price panel (Date + symbols) into arithmetic simple returns
#' at the same cadence, dropping the first row per symbol.
#'
#' @param prices A data frame or data.table with columns \code{Date} and one column
#'   per symbol containing adjusted prices at a common frequency (daily, weekly, monthly).
#'
#' @return A data frame with \code{Date} and one column per symbol containing simple returns
#'   \eqn{R_{t} = P_{t}/P_{t-1} - 1}.
#'
#' @examples
#' \donttest{
#'   data(sample_prices_weekly)
#'   rets <- panel_returns_simple(sample_prices_weekly)
#'   head(rets)
#' }
#'
#' @export
panel_returns_simple <- function(prices) {
  DT <- if (data.table::is.data.table(prices)) data.table::copy(prices) else data.table::as.data.table(prices)
  stopifnot("Date" %in% names(DT))
  syms <- setdiff(names(DT), "Date")
  R <- data.table::data.table(Date = DT$Date)
  for (nm in syms) {
    p <- as.numeric(DT[[nm]])
    R[[nm]] <- c(NA_real_, p[-1L] / head(p, -1L) - 1)
  }
  R
}
#' Portfolio returns from dated target weights
#'
#' @param weights Wide Date plus asset target-weight panel, optionally CASH.
#' @param prices Wide Date plus positive finite asset prices on the same dates.
#' @param cost_bps Nonnegative basis points per bought or sold risky-asset notional.
#' @details Targets at t apply to the following price interval. Costs include
#' initial purchases, cash transitions and trades restoring targets after drift.
#' Final-row trades are included. Initial costs are folded into the first
#' returned interval; subsequent costs use the endpoint's pre-cost equity.
#' This fractional-weight post-processing model does not alter target weights
#' or run_backtest's whole-share cash/positions. CASH earns zero.
#' @return Date and ret for the n-1 observed intervals.
#' @export
#' @examples
#' prices <- data.frame(Date = as.Date("2024-01-02") + 0:2,
#'                      A = c(100, 105, 103), B = c(50, 49, 51))
#' # Hold A over the first interval and B over the second.
#' weights <- data.frame(Date = prices$Date, A = c(1, 0, 0), B = c(0, 1, 1))
#' portfolio_returns(weights, prices)
portfolio_returns <- function(weights, prices, cost_bps = 0) {
  rate <- .pt_cost_rate(cost_bps)
  W <- data.table::as.data.table(data.table::copy(weights))
  P <- data.table::as.data.table(data.table::copy(prices))
  .pt_check_dates(W$Date, "weights"); .pt_check_dates(P$Date, "prices")
  if (!.pt_same_dates(W$Date, P$Date)) stop("Weights and prices must have identical dates; positional alignment is not sufficient.")
  cash <- setdiff(names(W), "Date")[tolower(setdiff(names(W), "Date")) == "cash"]
  if (length(cash) > 1L) stop("Multiple CASH columns.")
  syms <- setdiff(names(W), c("Date", cash))
  if (!length(syms) || !all(syms %in% names(P))) stop("Every weighted asset requires prices.")
  M <- as.matrix(W[, ..syms]); Q <- as.matrix(P[, ..syms])
  if (any(!is.finite(M)) || any(M < 0) || any(rowSums(M) > 1 + 1e-10)) stop("Only finite long-only asset weights with sums <= 1 are supported.")
  if (length(cash) && (any(!is.finite(W[[cash]]) | W[[cash]] < 0) ||
                      any(abs(rowSums(M) + W[[cash]] - 1) > 1e-10))) stop("Explicit CASH must equal residual allocation.")
  if (any(!is.finite(Q) | Q <= 0)) stop("Prices must be finite and positive.")
  n <- nrow(W)
  if (n < 2L) return(data.table::data.table(Date = W$Date[FALSE], ret = numeric()))
  relative <- Q[-1L, , drop = FALSE] / Q[-n, , drop = FALSE]
  gross <- rowSums(M[-n, , drop = FALSE] * (relative - 1))
  drift <- M[-n, , drop = FALSE] * relative / (1 + gross)
  # Sum of bought AND sold risky-asset notional / current pre-cost equity.
  traded <- rowSums(abs(M[-1L, , drop = FALSE] - drift))
  net <- .pt_net_returns(gross, rate * traded)
  initial <- rate * sum(M[1L, ])
  if (initial >= 1) stop("Initial costs exhaust capital.")
  net[1L] <- (1 + net[1L]) * (1 - initial) - 1
  data.table::data.table(Date = W$Date[-1L], ret = net)
}

#' Portfolio performance metrics
#'
#' @param ret_dt data.table/data.frame with columns `Date` and `ret`.
#' @param freq Integer periods-per-year for annualization (e.g., 52 or 252).
#' @param risk_free_rate Effective annual fraction. Sharpe uses all finite
#'   return rows, arithmetic excess and the supplied frequency. Omit synthetic
#'   initial zero rows when comparing to an elapsed-interval backtest report.
#' @return list with `total_return`, `ann_return`, `ann_vol`, `sharpe`, `max_drawdown`.
#' @export
#' @examples
#' weekly <- data.frame(Date = as.Date("2024-01-05") + 7 * 0:3,
#'                      ret = c(0.01, -0.02, 0.01, 0.005))
#' performance <- perf_metrics(weekly, freq = 52)
#' performance[c("total_return", "max_drawdown")]
perf_metrics <- function(ret_dt, freq = 52, risk_free_rate = 0) {
  stopifnot(all(c("Date","ret") %in% names(ret_dt)))
  r <- ret_dt$ret[is.finite(ret_dt$ret)]
  if (!length(r)) {
    return(list(total_return = NA_real_, ann_return = NA_real_,
                ann_vol = NA_real_, sharpe = NA_real_, max_drawdown = NA_real_))
  }
  n  <- length(r)
  TR <- prod(1 + r) - 1
  ann_ret <- (1 + TR)^(freq / n) - 1
  ann_vol <- stats::sd(r) * sqrt(freq)
  sharpe  <- .pt_ratios(r, freq, risk_free_rate)$sharpe_ratio

  # Include pre-return capital: the first loss (including deployment costs)
  # must count as a drawdown. Use the same finite observations as other metrics.
  wealth <- c(1, cumprod(1 + r))
  dd     <- wealth / cummax(wealth) - 1
  max_dd <- min(dd, na.rm = TRUE)

  list(total_return = TR, ann_return = ann_ret, ann_vol = ann_vol,
       sharpe = sharpe, max_drawdown = max_dd)
}


# ==== SIMPLE PARAMETER GRID TUNER ============================================

#' Quick grid tuning for tabular pipeline
#' @param grid list of vectors: `top_k`, `temperature`, `method`, `transform`.
#' @param cost_bps Requested proportional cost in basis points. Default `0`.
#'   Applied by portfolio_returns() as a post-processing charge per unit of
#'   bought plus sold risky-asset notional, including initial deployment.
#' @param freq re-annualization frequency (e.g., 52).
#' @param features_list List of feature panels.
#' @param labels Label panel.
#' @param prices Price panel used for backtests (Date + symbols).
#' @param fit_fn,predict_fn Model fit and predict functions.
#' @param schedule List with elements is, oos, step.
#' @param group Grouping mode for roll_fit_predict ('pooled'/'per_symbol'/'per_group').
#' @param selection_defaults Default selection settings (e.g., top_k).
#' @param weighting_defaults Default weighting settings (e.g., method, temperature).
#' @param caps Final exposure limits. The default is 8% per symbol.
#'   Supplying only `max_per_group` invokes the 10% per-symbol limit in
#'   [ml_backtest()]. Set both limits explicitly when comparing strategies.
#' @param group_map Optional Symbol->Group mapping.
#' @return data.table with metrics per grid row.
#' @export
#' @examples
#' data("sample_prices_weekly")
#' prices <- as.data.frame(sample_prices_weekly)[1:40, 1:5]
#' momentum <- calc_momentum(prices, lookback = 4)
#' labels <- make_labels(prices, horizon = 1)
#'
#' # Predict next week's return with a linear model.
#' fit <- function(X, y) stats::lm.fit(cbind(1, X), y)$coefficients
#' predict_return <- function(model, X) as.numeric(cbind(1, X) %*% model)
#'
#' # Hold one or two stocks with the highest predicted returns.
#' results <- tune_ml_backtest(
#'   list(momentum), labels, prices, fit, predict_return,
#'   schedule = list(is = 20, oos = 10, step = 10),
#'   grid = list(top_k = 1:2, method = "equal"),
#'   caps = list(max_per_symbol = 1)
#' )
#' results
tune_ml_backtest <- function(features_list, labels, prices,
                             fit_fn, predict_fn,
                             schedule = list(is = 104L, oos = 4L, step = 4L),
                             grid = list(
                               top_k = c(10L, 15L),
                               temperature = c(8, 12),
                               method = c("softmax","rank"),
                               transform = c("zscore")
                             ),
                             group = "pooled",
                             selection_defaults = list(top_k = 15L, max_per_group = NULL),
                             weighting_defaults = list(method = "softmax", temperature = 12, floor = 0),
                             caps = list(max_per_symbol = 0.08),
                             group_map = NULL,
                             cost_bps = 0,
                             freq = 52) {

  # build all parameter combinations
  combos <- do.call(base::expand.grid, c(grid, stringsAsFactors = FALSE))
  rows <- vector("list", nrow(combos))

  for (i in seq_len(nrow(combos))) {
    params <- as.list(combos[i, , drop = FALSE])

    sel <- selection_defaults
    if (!is.null(params$top_k))          sel$top_k <- as.integer(params$top_k)
    if (!is.null(params$max_per_group))  sel$max_per_group <- as.integer(params$max_per_group)

    wt <- weighting_defaults
    if (!is.null(params$method))       wt$method <- params$method
    if (!is.null(params$temperature))  wt$temperature <- as.numeric(params$temperature)
    tr <- if (!is.null(params$transform)) params$transform else "none"

    res <- ml_backtest(
      features_list   = features_list,
      labels          = labels,
      fit_fn          = fit_fn,
      predict_fn      = predict_fn,
      schedule        = schedule,
      group           = group,
      transform       = tr,
      selection       = sel,
      group_map       = group_map,
      weighting       = wt,
      caps            = caps,
      prices          = prices,
      initial_capital = 1e5,
      name            = "grid"
    )

    # Apply the requested costs to fractional portfolio returns.
    pr  <- portfolio_returns(res$weights, prices, cost_bps = cost_bps)
    met <- perf_metrics(pr, freq = freq)

    rows[[i]] <- c(params, list(
      total_return = met$total_return,
      ann_return   = met$ann_return,
      ann_vol      = met$ann_vol,
      sharpe       = met$sharpe,
      max_dd       = met$max_drawdown
    ))
  }

  data.table::rbindlist(lapply(rows, data.table::as.data.table), fill = TRUE)[order(-sharpe)]
}



# ==== SEQUENCE BUILDING & RAM GUARDS =========================================

.seq_mem_bytes <- function(n_samples, steps, p) {
  as.double(n_samples) * as.double(steps) * as.double(p) * 8.0  # doubles
}
.human_bytes <- function(b) {
  units <- c("B","KB","MB","GB","TB"); i <- 1L
  while (b >= 1024 && i < length(units)) { b <- b/1024; i <- i+1L }
  sprintf("%.2f %s", b, units[i])
}

# Align a list of feature panels + a label panel on common symbols/dates
.align_features_labels <- function(features_list, labels) {
  as_dt_sorted <- function(x) {
    dx <- if (data.table::is.data.table(x)) data.table::copy(x) else data.table::as.data.table(x)
    if (!"Date" %in% names(dx)) stop("Panel missing 'Date' column")
    if (!inherits(dx$Date, "Date")) dx[, Date := as.Date(Date)]
    data.table::setorderv(dx, "Date")
    .pt_check_dates(dx$Date, "ML panel")
    dx
  }
  F_list <- lapply(features_list, as_dt_sorted)
  Lbl    <- as_dt_sorted(labels)

  feat_syms <- lapply(F_list, function(d) setdiff(names(d), "Date"))
  lab_syms  <- setdiff(names(Lbl), "Date")
  syms      <- Reduce(intersect, c(feat_syms, list(lab_syms)))
  if (!length(syms)) stop("No common symbol columns across features and labels.")

  dates <- Reduce(function(a, b) unique(a[a %in% b]), c(lapply(F_list, `[[`, "Date"), list(Lbl$Date)))
  if (!length(dates)) stop("No common dates across features and labels.")

  F_list <- lapply(F_list, function(d) d[d[["Date"]] %in% dates, c("Date", syms), with = FALSE])
  Lbl    <- Lbl[Lbl[["Date"]] %in% dates, c("Date", syms), with = FALSE]
  list(features = F_list, labels = Lbl, dates = dates, symbols = syms)
}

# Build (samples x steps x p) sequences + y safely, with RAM guard
# NOTE: for research hygiene, DO NOT normalize here (to avoid leakage).
as_sequences <- function(features_list, labels, steps = 26L, horizon = 4L,
                         symbols = NULL,
                         min_dates_per_symbol = NULL,
                         max_samples = NULL,
                         sample_mode = c("tail","head","random"),
                         mem_budget_gb = getOption("PortfolioTesteR.ml.max_mem_gb", 1),
                         return = c("array")) {
  sample_mode <- match.arg(sample_mode)
  return      <- match.arg(return)

  ALN <- .align_features_labels(features_list, labels)
  F_list <- ALN$features; L <- ALN$labels
  dates  <- ALN$dates;    syms <- if (is.null(symbols)) ALN$symbols else intersect(ALN$symbols, symbols)
  p <- length(F_list); n <- length(dates)

  if (is.null(min_dates_per_symbol)) min_dates_per_symbol <- steps + horizon
  keep_syms <- syms[vapply(syms, function(s) {
    all(vapply(F_list, function(FX) sum(is.finite(FX[[s]])) >= min_dates_per_symbol, FUN.VALUE = TRUE))
  }, FUN.VALUE = TRUE)]
  if (!length(keep_syms)) stop("No symbols meet 'min_dates_per_symbol' requirement.")
  syms <- keep_syms

  # possible decision indices t (sequence ends at t; label at t)
  t_start <- steps
  t_end   <- n - horizon
  if (t_end < t_start) stop("Not enough dates for the requested steps/horizon.")
  t_idx   <- t_start:t_end

  # pre-count samples (pooled across symbols)
  n_samples <- length(t_idx) * length(syms)
  est_bytes <- .seq_mem_bytes(n_samples, steps, p)
  if (est_bytes > (mem_budget_gb * 1024^3) && is.null(max_samples)) {
    stop(sprintf(
      "Sequence build would allocate ~%s (samples~%d, steps=%d, p=%d) > budget=%.2f GB.\nSet max_samples=... or reduce steps/features.",
      .human_bytes(est_bytes), n_samples, steps, p, mem_budget_gb
    ))
  }
  if (!is.null(max_samples) && max_samples < n_samples) {
    # subselect (t, symbol) pairs
    pairs <- expand.grid(t = t_idx, s = syms, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    pick_ix <- switch(sample_mode,
                      tail   = tail(seq_len(nrow(pairs)), max_samples),
                      head   = seq_len(max_samples),
                      random = sample.int(nrow(pairs), max_samples)
    )
    pairs <- pairs[pick_ix, , drop = FALSE]
  } else {
    pairs <- expand.grid(t = t_idx, s = syms, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  }

  S <- nrow(pairs)
  X <- array(NA_real_, dim = c(S, steps, p))
  y <- rep(NA_real_, S)

  # fill
  for (i in seq_len(S)) {
    t <- pairs$t[i]
    s <- pairs$s[i]
    # build [steps x p]
    for (j in seq_len(p)) {
      v <- F_list[[j]][[s]]
      seg <- v[(t - steps + 1):t]
      X[i, , j] <- as.numeric(seg)
    }
    y[i] <- as.numeric(L[[s]][t])
  }

  list(
    X = X,                 # [S x steps x p]
    y = y,                 # [S]
    pairs = pairs,         # data.frame with (t, s)
    dates = dates,
    symbols = syms,
    steps = steps,
    p = p,
    horizon = horizon,
    meta = list(
      est_bytes = est_bytes,
      est_human = .human_bytes(est_bytes),
      built_bytes = .seq_mem_bytes(S, steps, p),
      built_human = .human_bytes(.seq_mem_bytes(S, steps, p))
    )
  )
}

# Flatten [S x steps x p] to [S x (steps*p)] (for linear / tree models)
.flatten_seq3d_to_2d <- function(X3) {
  d <- dim(X3); stopifnot(length(d) == 3L)
  matrix(aperm(X3, c(1,2,3)), nrow = d[1], ncol = d[2]*d[3])
}

# Simple IS-only scaler (mean/sd per column) to avoid leakage
.compute_scaler_2d <- function(X2) {
  m <- colMeans(X2, na.rm = TRUE)
  s <- apply(X2, 2L, stats::sd, na.rm = TRUE)
  s[!is.finite(s) | s == 0] <- 1
  list(mean = m, sd = s)
}
.apply_scaler_2d <- function(X2, scaler) {
  sweep(sweep(X2, 2L, scaler$mean, "-"), 2L, scaler$sd, "/")
}

#' Rolling fit/predict for sequence models (flattened steps-by-p features)
#'
#' @param features_list list of panels to be stacked over `steps` history.
#' @param labels future-return panel aligned to the features.
#' @param steps int; lookback length (e.g., 26).
#' @param horizon int; label horizon (e.g., 4).
#' @param normalize `"none"`, `"zscore"`, or `"minmax"` applied using IS data only.
#' @param min_train_samples Optional minimum IS samples required to fit; if not met, skip fit.
#' @inheritParams roll_fit_predict
#' @return wide panel of scores.
#' @export
#' @examples
#' \donttest{
#' data(sample_prices_weekly); data(sample_prices_daily)
#' # 25 weeks of initial lags, 104 training weeks and two 4-week forecasts
#' sample_prices_weekly <- head(sample_prices_weekly, 137)
#' mom <- panel_lag(calc_momentum(sample_prices_weekly, 12), 1)
#' vol <- panel_lag(align_to_timeframe(
#'   calc_rolling_volatility(sample_prices_daily, 20),
#'   sample_prices_weekly$Date, "forward_fill"), 1)
#' Y <- make_labels(sample_prices_weekly, horizon = 4, type = "log")
#' fit_lm  <- function(X,y){ Xc <- cbind(1,X); list(coef=stats::lm.fit(Xc,y)$coefficients) }
#' pred_lm <- function(m,X){ as.numeric(cbind(1,X) %*% m$coef) }
#' S <- roll_fit_predict_seq(list(mom=mom, vol=vol), Y,
#'                           steps = 26, horizon = 4,
#'                           fit_fn = fit_lm, predict_fn = pred_lm,
#'                           is_periods = 104, oos_periods = 4, step = 4)
#' tail(as.data.frame(S)[1:4], 4)
#' }
#' @param label_horizon Optional nonnegative horizon on the original label grid.
#'   By default, use endpoint dates attached by make_labels(). Custom tabular
#'   labels require an explicit horizon; zero asserts contemporaneous targets.
roll_fit_predict_seq <- function(features_list, labels,
                                 steps = 26L, horizon = 4L,
                                 fit_fn, predict_fn,
                                 is_periods = 156L, oos_periods = 4L, step = 4L,
                                 group = c("pooled","per_symbol","per_group"),
                                 group_map = NULL,
                                 normalize = c("none","zscore","minmax"),
                                 min_train_samples = 50L,
                                 na_action = c("omit","zero"), label_horizon = NULL) {
  endpoints <- .pt_label_end_dates(labels, if (is.null(label_horizon) && is.null(attr(labels, "label_end_dates"))) horizon else label_horizon)
  is_periods <- .pt_integer(is_periods, "is_periods", 1L)
  oos_periods <- .pt_integer(oos_periods, "oos_periods", 1L)
  step <- .pt_integer(step, "step", 1L)


  group     <- match.arg(group)
  normalize <- match.arg(normalize)
  na_action <- match.arg(na_action)

  # --- Coerce/sort & align common symbols/dates
  as_dt_sorted <- function(x) {
    dx <- if (data.table::is.data.table(x)) data.table::copy(x) else data.table::as.data.table(x)
    if (!"Date" %in% names(dx)) stop("Panel missing 'Date' column")
    if (!inherits(dx$Date, "Date")) dx[, Date := as.Date(Date)]
    data.table::setorderv(dx, "Date")
    .pt_check_dates(dx$Date, "ML panel")
    dx
  }
  F_list <- lapply(features_list, as_dt_sorted)
  Lbl    <- as_dt_sorted(labels)

  feat_syms    <- lapply(F_list, function(d) setdiff(names(d), "Date"))
  lab_syms     <- setdiff(names(Lbl), "Date")
  syms         <- Reduce(intersect, c(feat_syms, list(lab_syms)))
  if (!length(syms)) stop("No common symbol columns across features and labels.")
  dates_common <- Reduce(function(a, b) unique(a[a %in% b]), c(lapply(F_list, `[[`, "Date"), list(Lbl$Date)))
  if (!length(dates_common)) stop("No common dates across features and labels.")

  F_list <- lapply(F_list, function(d) d[d[["Date"]] %in% dates_common, c("Date", syms), with = FALSE])
  Lbl    <- Lbl[Lbl[["Date"]] %in% dates_common, c("Date", syms), with = FALSE]

  dates <- Lbl$Date
  p     <- length(F_list)               # number of feature panels
  n     <- length(dates)

  # memory heads-up
  .seq_mem_warn(n_samples = max(0L, (is_periods - steps + 1L)) * length(syms),
                steps = steps, p = p, max_bytes = 1e8)

  # helpers ----------------------------------------------------------
  seq_vec_at <- function(t_idx, sym) {
    if (t_idx - steps + 1L < 1L) return(NULL)
    out <- numeric(steps * p)
    pos <- 1L
    for (j in seq_len(p)) {
      x <- as.numeric(F_list[[j]][[sym]])
      seg <- x[(t_idx - steps + 1L):t_idx]
      out[pos:(pos + steps - 1L)] <- seg
      pos <- pos + steps
    }
    if (any(!is.finite(out))) {
      if (na_action == "omit") return(NULL)
      if (na_action == "zero") out[!is.finite(out)] <- 0
    }
    out
  }

  normalize_fit <- function(Xis) {
    if (normalize == "none") return(list(transform = function(M) M))
    if (normalize == "zscore") {
      mu <- colMeans(Xis, na.rm = TRUE)
      sdv <- apply(Xis, 2L, stats::sd, na.rm = TRUE); sdv[!is.finite(sdv) | sdv == 0] <- 1
      list(transform = function(M) sweep(sweep(M, 2L, mu, "-"), 2L, sdv, "/"))
    } else { # minmax
      mn <- apply(Xis, 2L, min, na.rm = TRUE)
      mx <- apply(Xis, 2L, max, na.rm = TRUE)
      rng <- mx - mn; rng[!is.finite(rng) | rng == 0] <- 1
      list(transform = function(M) sweep(sweep(M, 2L, mn, "-"), 2L, rng, "/"))
    }
  }

  if (group == "per_group") {
    if (is.null(group_map)) stop("group_map is required when group='per_group'")
    GM <- .pt_model_groups(syms, group_map)
    sym2grp <- setNames(GM$Group, GM$Symbol)
    groups  <- unique(GM$Group)
  }

  # output scores
  S <- data.table::data.table(Date = dates)
  for (nm in syms) S[[nm]] <- NA_real_

  i <- max(steps, 1L)
  while (TRUE) {
    is_start <- i
    is_end   <- i + is_periods - 1L
    oos_end  <- is_end + oos_periods
    if (oos_end > n) break

    build_is_design <- function(sym_subset = syms) {
      Xis <- NULL; yis <- NULL
      for (t in .pt_mature_rows(dates, endpoints, is_start, is_end)) for (nm in sym_subset) {
        xv <- seq_vec_at(t, nm); yv <- as.numeric(Lbl[[nm]][t])
        if (!is.null(xv) && is.finite(yv)) {
          Xis <- if (is.null(Xis)) matrix(xv, nrow = 1L) else rbind(Xis, xv)
          yis <- c(yis, yv)
        }
      }
      list(Xis = Xis, yis = yis)
    }

    if (group == "pooled") {
      D <- build_is_design(syms)
      if (!is.null(D$Xis) && length(D$yis) >= min_train_samples) {
        scal  <- normalize_fit(D$Xis)
        model <- list(obj = fit_fn(scal$transform(D$Xis), D$yis), scal = scal)
      } else model <- NULL

    } else if (group == "per_symbol") {
      model <- vector("list", length(syms)); names(model) <- syms
      for (nm in syms) {
        D <- build_is_design(sym_subset = nm)
        if (!is.null(D$Xis) && length(D$yis) >= min_train_samples) {
          scal <- normalize_fit(D$Xis)
          model[[nm]] <- list(obj = fit_fn(scal$transform(D$Xis), D$yis), scal = scal)
        }
      }

    } else { # per_group
      model <- vector("list", length(groups)); names(model) <- groups
      for (g in groups) {
        sym_g <- intersect(syms, GM$Symbol[GM$Group == g])
        if (!length(sym_g)) next
        D <- build_is_design(sym_subset = sym_g)
        if (!is.null(D$Xis) && length(D$yis) >= min_train_samples) {
          scal <- normalize_fit(D$Xis)
          model[[g]] <- list(obj = fit_fn(scal$transform(D$Xis), D$yis), scal = scal)
        }
      }
    }

    # OOS scoring
    for (t in (is_end + 1L):oos_end) {
      for (nm in syms) {
        xv <- seq_vec_at(t, nm); if (is.null(xv)) next
        sc <- NA_real_
        if (group == "pooled") {
          if (!is.null(model)) sc <- as.numeric(predict_fn(model$obj, model$scal$transform(matrix(xv, nrow = 1L))))
        } else if (group == "per_symbol") {
          mdl <- model[[nm]]
          if (!is.null(mdl)) sc <- as.numeric(predict_fn(mdl$obj, mdl$scal$transform(matrix(xv, nrow = 1L))))
        } else {
          g <- sym2grp[[nm]]; mdl <- model[[g]]
          if (!is.null(mdl)) sc <- as.numeric(predict_fn(mdl$obj, mdl$scal$transform(matrix(xv, nrow = 1L))))
        }
        S[[nm]][t] <- sc
      }
    }

    i <- i + step
  }

  S
}



#' One-call backtest wrapper (sequence features)
#' @inheritParams roll_fit_predict_seq
#' @inheritParams ml_backtest
#' @return list: `scores`, `mask`, `weights`, `backtest`.
#' @export
#' @examples
#' prices <- head(simulate_example_market(seed = 42)$weekly, 63)
#' # The 12-week lookback and one-week lag leave early readings unavailable.
#' momentum <- panel_lag(calc_momentum(prices, lookback = 12), 1)
#' returns <- make_labels(prices, horizon = 1, type = "simple")
#' # Use four readings to predict next week's return.
#' model <- ml_make_seq_model("linear", steps = 4)
#'
#' # Fit on a rolling 52-week window for two four-week forecast blocks.
#' result <- ml_backtest_seq(
#'   features_list = list(momentum = momentum),
#'   labels = returns, steps = 4, horizon = 1,
#'   fit_fn = model$fit, predict_fn = model$predict,
#'   schedule = list(is = 52, oos = 4, step = 4),
#'   selection = list(top_k = 5), weighting = list(method = "equal"),
#'   caps = list(max_per_symbol = 0.20), prices = prices
#' )
#'
#' rebalance_calendar(result$weights)
#' trades <- as.data.frame(result$backtest$transactions)
#' head(trades[c("Date", "Symbol", "Shares")], 5)
ml_backtest_seq <- function(features_list,
                            labels,
                            steps = 26L, horizon = 4L,
                            fit_fn, predict_fn,
                            schedule        = list(is = 156L, oos = 4L, step = 4L),
                            group           = c("pooled","per_symbol","per_group"),
                            group_map       = NULL,
                            normalize       = c("none","zscore","minmax"),
                            selection       = list(top_k = 15L, max_per_group = NULL),
                            weighting       = list(method = "softmax", temperature = 12, floor = 0),
                            caps            = list(max_per_symbol = 0.10, max_per_group = NULL),
                            prices,
                            initial_capital = 1e5,
                            name            = "SEQ backtest") {
  group     <- match.arg(group)
  normalize <- match.arg(normalize)
  

  # roll sequence scores
  S <- roll_fit_predict_seq(features_list, labels,
                            steps = steps, horizon = horizon,
                            fit_fn = fit_fn, predict_fn = predict_fn,
                            is_periods = schedule$is, oos_periods = schedule$oos, step = schedule$step,
                            group = group, group_map = group_map,
                            normalize = normalize)

  # optional transform
  Sc <- transform_scores(S, method = "zscore")

  # selection (with optional group cap)
  mask <- if (!is.null(selection$max_per_group)) {
    select_top_k_scores_by_group(Sc, k = selection$top_k %||% 15L,
                                 group_map = group_map, max_per_group = selection$max_per_group)
  } else {
    select_top_k_scores(Sc, k = selection$top_k %||% 15L)
  }
  Sc_sel <- data.table::copy(Sc)
  syms <- setdiff(names(Sc_sel), "Date")
  for (nm in syms) Sc_sel[[nm]][!mask[[nm]]] <- NA_real_

  # weights
  W0 <- weight_from_scores(Sc_sel,
                           method      = weighting$method %||% "softmax",
                           temperature = weighting$temperature %||% 12,
                           floor       = weighting$floor %||% 0)
  W  <- cap_exposure(W0,
                     caps      = list(max_per_symbol = caps$max_per_symbol %||% 0.10,
                                      max_per_group  = caps$max_per_group %||% NULL),
                     group_map = group_map,
                     renorm    = TRUE)

  # align prices to S$Date & backtest
  Px <- if (data.table::is.data.table(prices)) data.table::copy(prices) else data.table::as.data.table(prices)
  if (!inherits(Px$Date, "Date")) Px[, Date := as.Date(Date)]
  data.table::setorderv(Px, "Date")
  Px_aligned <- Px[Px$Date %in% S$Date, c("Date", syms), with = FALSE]

  BT <- run_backtest(Px_aligned, W, initial_capital, name)
  list(scores = S, mask = mask, weights = W, backtest = BT)
}


# ==== LIGHTWEIGHT DIAGNOSTICS FOR SEQUENCES ===================================


#' Membership stability across dates
#' @param mask logical mask panel from selection.
#' @return data.table with `Date, stability` (Jaccard vs previous date).
#' @export
#' @examples
#' scores <- data.frame(Date = as.Date("2024-01-02") + 0:2,
#'                      A = c(3, 3, 2), B = c(2, 1, 1), C = c(1, 2, 3))
#' leaders <- select_top_k_scores(scores, k = 2)
#' leaders
#' membership_stability(leaders)
membership_stability <- function(mask) {
  DT <- if (data.table::is.data.table(mask)) data.table::copy(mask) else data.table::as.data.table(mask)
  syms <- setdiff(names(DT), "Date")
  if (nrow(DT) < 2) return(DT[, .(Date, stability = NA_real_)])
  stab <- rep(NA_real_, nrow(DT))
  prev <- as.logical(DT[1, ..syms])
  for (r in 2:nrow(DT)) {
    cur <- as.logical(DT[r, ..syms])
    both <- sum(prev | cur)
    kept <- sum(prev & cur)
    stab[r] <- if (both > 0) kept / both else NA_real_
    prev <- cur
  }
  data.table::data.table(Date = DT$Date, stability = stab)
}



group_exposure <- function(weights, group_map) {
  DT <- if (data.table::is.data.table(weights)) data.table::copy(weights) else data.table::as.data.table(weights)
  syms <- setdiff(names(DT), "Date")
  GM <- validate_group_map(syms, group_map)
  groups <- unique(GM$Group)
  out <- data.table::data.table(Date = DT$Date)
  for (g in groups) out[[g]] <- NA_real_
  for (r in seq_len(nrow(DT))) {
    w <- as.numeric(DT[r, ..syms]); names(w) <- syms
    for (g in groups) {
      in_g <- GM$Symbol[GM$Group == g]
      out[[g]][r] <- sum(w[names(w) %in% in_g], na.rm = TRUE)
    }
  }
  out
}




# ==== PURGED/EMBARGOED CV FOR SEQUENCES ======================================

# Contiguous K-folds on decision indices with purge/embargo around validation.
purged_folds <- function(t_idx, k = 3L, purge = 0L, embargo = 0L) {
  t_idx <- sort(unique(as.integer(t_idx)))
  n <- length(t_idx)
  if (k < 2L || n < k) stop("Not enough samples for k folds")
  cuts <- floor(seq(0, n, length.out = k + 1L))
  folds <- vector("list", k)
  for (i in seq_len(k)) {
    vr  <- seq.int(cuts[i] + 1L, cuts[i + 1L])
    val <- t_idx[vr]
    lb  <- min(val) - purge
    ub  <- max(val) + embargo
    train <- t_idx[t_idx < lb | t_idx > ub]
    folds[[i]] <- list(train = train, val = val)
  }
  folds
}

# Internal: build sequences for an arbitrary set of decision indices (pooled).
.seq_build_from_indices <- function(F_list, Lbl, t_idx, syms, steps,
                                    na_action = c("omit","zero")) {
  na_action <- match.arg(na_action)
  if (!length(t_idx)) return(NULL)
  p <- length(F_list)
  pairs <- expand.grid(t = t_idx, s = syms, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  S <- nrow(pairs)
  X3 <- array(NA_real_, dim = c(S, steps, p))
  y  <- rep(NA_real_, S)
  keep <- rep(TRUE, S)
  for (i in seq_len(S)) {
    t <- pairs$t[i]; s <- pairs$s[i]
    if ((t - steps + 1L) < 1L) { keep[i] <- FALSE; next }
    ok_sample <- TRUE
    for (j in seq_len(p)) {
      v <- F_list[[j]][[s]][(t - steps + 1L):t]
      if (any(!is.finite(v))) {
        if (na_action == "omit") { ok_sample <- FALSE; break }
        v[!is.finite(v)] <- 0
      }
      X3[i, , j] <- as.numeric(v)
    }
    yy <- as.numeric(Lbl[[s]][t])
    if (!is.finite(yy) && na_action == "omit") ok_sample <- FALSE
    if (!ok_sample) { keep[i] <- FALSE } else { y[i] <- if (is.finite(yy)) yy else 0 }
  }
  if (!any(keep)) return(NULL)
  list(X3 = X3[keep, , , drop = FALSE],
       y  = y [keep],
       pairs = pairs[keep, , drop = FALSE])
}



#' Forward-only purged CV for sequence models inside the IS window
#'
#' Validation labels must mature by the outer IS cutoff. Each training fold
#' uses only labels ending before its first validation date; future blocks
#' are never training data. Folds without eligible training samples are skipped.
#'
#' @param features_list List of feature panels (Date + symbols) for sequences.
#' @param labels        Label panel aligned to features (Date + symbols).
#' @param is_start,is_end Inclusive IS window indices (on aligned dates).
#' @param steps_grid    Integer vector of candidate sequence lengths.
#' @param horizon       Forecast horizon (periods ahead).
#' @param fit_fn        Function (X, y) -> model for sequences.
#' @param predict_fn    Function (model, Xnew) -> numeric scores.
#' @param k             Number of CV folds.
#' @param purge         Gap (obs) removed between train/val within folds (default uses steps).
#' @param embargo       Embargo (obs) after validation to avoid bleed (default uses horizon).
#' @param group         Only 'pooled' is currently supported.
#' @param max_train_samples Optional cap on IS samples per fold.
#' @param max_val_samples   Optional cap on validation samples per fold.
#' @param na_action     How to handle NA features ('omit' or 'zero').
#' @param metric        'spearman' or negative 'rmse' (higher scores rank first).
#'
#' @return data.table with columns like `steps`, `folds`, and CV `score`.
#' @export
#' @examples
#' data("sample_prices_weekly")
#' prices <- as.data.frame(sample_prices_weekly)[1:40, 1:5]
#' momentum <- calc_momentum(prices, lookback = 4)
#' labels <- make_labels(prices, horizon = 1)
#'
#' # Predict next week's return with a linear model.
#' fit <- function(X, y) stats::lm.fit(cbind(1, X), y)$coefficients
#' predict_return <- function(model, X) as.numeric(cbind(1, X) %*% model)
#'
#' # Compare two and four weeks of inputs within the training sample.
#' cv_tune_seq(
#'   list(momentum), labels, is_start = 8, is_end = 40,
#'   steps_grid = c(2, 4), horizon = 1,
#'   fit_fn = fit, predict_fn = predict_return
#' )
cv_tune_seq <- function(features_list, labels,
                        is_start, is_end,
                        steps_grid = c(12L, 26L, 52L),
                        horizon = 4L,
                        fit_fn, predict_fn,
                        k = 3L, purge = NULL, embargo = NULL,
                        group = c("pooled"),
                        max_train_samples = NULL, max_val_samples = NULL,
                        na_action = c("omit","zero"),
                        metric = c("spearman","rmse")) {
  endpoints <- .pt_label_end_dates(labels, if (is.null(attr(labels, "label_end_dates"))) horizon else NULL)

  group    <- match.arg(group)
  stopifnot(group == "pooled")  # per-symbol CV omitted to keep it light
  na_action<- match.arg(na_action)
  metric   <- match.arg(metric)

  ALN <- .align_features_labels(features_list, labels)
  F_list <- ALN$features; Lbl <- ALN$labels
  dates <- ALN$dates;     syms <- ALN$symbols
  n <- length(dates)

  out <- data.table::data.table(steps = steps_grid, folds = NA_integer_,
                                score = NA_real_, metric = metric)

  for (g in seq_along(steps_grid)) {
    steps <- as.integer(steps_grid[g])
    # earliest usable t must be >= steps
    is_lo <- max(is_start, steps)
    is_hi <- min(is_end, n)
    if (is_hi < is_lo) { next }
    t_idx <- .pt_mature_rows(dates, endpoints, is_lo, is_hi)
    if (length(t_idx) < k) next

    # default purge/embargo
    pur <- if (is.null(purge)) steps else purge
    emb <- if (is.null(embargo)) horizon else embargo

    FOLDS <- purged_folds(t_idx, k = k, purge = pur, embargo = emb)
    fold_scores <- c()

    for (fd in FOLDS) {
      cutoff <- dates[min(fd$val)]
      ends <- endpoints$LabelEnd[match(dates[fd$train], endpoints$Date)]
      fd$train <- fd$train[dates[fd$train] < cutoff & !is.na(ends) & ends < cutoff]
      if (!length(fd$train)) next
      TR <- .seq_build_from_indices(F_list, Lbl, fd$train, syms, steps, na_action)
      VL <- .seq_build_from_indices(F_list, Lbl, fd$val,   syms, steps, na_action)
      if (is.null(TR) || is.null(VL)) next

      # optional downsampling for RAM/time control
      if (!is.null(max_train_samples) && nrow(TR$pairs) > max_train_samples) {
        keep <- sample.int(nrow(TR$pairs), max_train_samples)
        TR$X3 <- TR$X3[keep, , , drop = FALSE]; TR$y <- TR$y[keep]
      }
      if (!is.null(max_val_samples) && nrow(VL$pairs) > max_val_samples) {
        keep <- sample.int(nrow(VL$pairs), max_val_samples)
        VL$X3 <- VL$X3[keep, , , drop = FALSE];  VL$y <- VL$y[keep]
      }

      Xtr <- .flatten_seq3d_to_2d(TR$X3)
      Xvl <- .flatten_seq3d_to_2d(VL$X3)

      scaler <- .compute_scaler_2d(Xtr)
      Xtr_s  <- .apply_scaler_2d(Xtr, scaler)
      Xvl_s  <- .apply_scaler_2d(Xvl, scaler)

      model <- fit_fn(Xtr_s, TR$y)
      pred  <- as.numeric(predict_fn(model, Xvl_s))

      if (metric == "spearman") {
        sc <- suppressWarnings(stats::cor(pred, VL$y, method = "spearman", use = "complete.obs"))
      } else { # rmse
        sc <- sqrt(mean((pred - VL$y)^2, na.rm = TRUE))
        sc <- -sc  # higher is better
      }
      if (is.finite(sc)) fold_scores <- c(fold_scores, sc)
    }

    if (length(fold_scores)) {
      out$folds[g] <- length(fold_scores)
      out$score[g] <- mean(fold_scores)
    }
  }

  out[order(-score)]
}



# ==== WALK-FORWARD ENUMERATION & SWEEP (TABULAR) ==============================

.wf_enumerate_windows <- function(dates, is, oos, step) {
  n <- length(dates)
  out <- data.table::data.table(
    is_start = integer(), is_end = integer(),
    oos_start = integer(), oos_end = integer()
  )
  i <- 1L
  while (TRUE) {
    is_start <- i
    is_end   <- i + is - 1L
    oos_end  <- is_end + oos
    if (oos_end > n) break
    out <- rbind(out, data.table::data.table(
      is_start = is_start, is_end = is_end,
      oos_start = is_end + 1L, oos_end = oos_end
    ))
    i <- i + step
  }
  out
}

.expand_grid_list <- function(grid) {
  stopifnot(is.list(grid), length(grid) >= 1)
  keys <- names(grid)
  comb <- do.call(expand.grid, c(grid, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE))
  data.table::as.data.table(comb)
}

# Compute per-window OOS metrics from Scores/Weights/Labels/Prices slices
.wf_window_metrics <- function(scores, labels, weights, prices, oos_dates, freq = 52,
                               ic_method = "spearman") {
  # Slice to OOS date range
  in_rng <- scores$Date %in% oos_dates
  S <- scores[in_rng]
  L <- labels[labels$Date %in% oos_dates]
  W <- weights[weights$Date %in% oos_dates]
  P <- prices[prices$Date %in% oos_dates]

  # IC over OOS dates
  ics <- ic_series(S, L, method = ic_method)
  ic_mean <- mean(ics$IC, na.rm = TRUE)

  # Portfolio returns (optionally cost-aware; call site can pre-apply)
  rets <- portfolio_returns(W, P)
  r <- rets$ret
  mu <- mean(r, na.rm = TRUE) * freq
  sd <- stats::sd(r, na.rm = TRUE) * sqrt(freq)
  sharpe <- if (is.finite(sd) && sd > 0) mu / sd else NA_real_

  data.table::data.table(ic = ic_mean, ann_return = mu, sharpe = sharpe)
}


#' Walk-forward sweep of tabular configs (window-wise distribution of metrics)
#' @param max_windows optional limit for speed.
#' @param features_list List of feature panels.
#' @param labels Label panel.
#' @param prices Price panel for backtests.
#' @param fit_fn,predict_fn Model fit and predict functions.
#' @param schedule List with elements is, oos, step.
#' @param grid Named parameter vectors. Optional max_per_group is an
#'   integer stock count per group. top_k limits the total number selected.
#' @param caps Exposure limits after selection. The default is 8% per symbol.
#'   Supplying only `max_per_group` here leaves individual weights uncapped.
#'   To compare with [ml_backtest()], specify both limits explicitly, for
#'   example `caps = list(max_per_symbol = 1, max_per_group = 0.40)`.
#' @param group_map Optional Symbol->Group mapping for group caps/selection.
#' @param freq Observations per year for annualisation (e.g., 52 for weekly).
#' @param cost_bps Requested proportional cost in basis points. Default `0`.
#'   Applied by portfolio_returns() as a post-processing charge per unit of
#'   bought plus sold risky-asset notional, including initial deployment.
#' @param ic_method IC method ('spearman' or 'pearson').
#' @details The sweep fits a pooled model for each feature separately and
#'   averages its predictions across features. [ml_backtest()] fits the
#'   features jointly.
#' @return A data.table with the evaluated settings and summaries across test
#'   windows. If the grid supplies `max_per_group`, this column records the
#'   stock count limit. `annret_mean` is the average of the arithmetic mean
#'   return in each window multiplied by `freq`.
#' @export
#' @examples
#' data("sample_prices_weekly")
#' prices <- as.data.frame(sample_prices_weekly)[1:40, 1:5]
#' momentum <- calc_momentum(prices, lookback = 4)
#' labels <- make_labels(prices, horizon = 1)
#'
#' # Predict next week's return with a linear model.
#' fit <- function(X, y) stats::lm.fit(cbind(1, X), y)$coefficients
#' predict_return <- function(model, X) as.numeric(cbind(1, X) %*% model)
#'
#' # Compare the two holdings rules across successive test windows.
#' results <- wf_sweep_tabular(
#'   list(momentum), labels, prices, fit, predict_return,
#'   schedule = list(is = 20, oos = 10, step = 10),
#'   grid = list(top_k = 1:2, method = "equal", transform = "none"),
#'   caps = list(max_per_symbol = 1)
#' )
#' as.data.frame(results)[c("top_k", "n_windows", "sharpe_med")]
wf_sweep_tabular <- function(features_list, labels, prices,
                             fit_fn, predict_fn,
                             schedule = list(is = 104L, oos = 4L, step = 4L),
                             grid = list(top_k = c(10L,15L),
                                         temperature = c(8,12),
                                         method = c("softmax","rank"),
                                         transform = c("zscore")),
                             caps = list(max_per_symbol = 0.08, max_per_group = NULL),
                             group_map = NULL,
                             freq = 52,           # periods/year for annualization
                             cost_bps = 0,        # post-processed costs on traded asset notional
                             max_windows = NULL,  # throttle for speed
                             ic_method = "spearman") {
  endpoints <- .pt_label_end_dates(labels)


  # Align once
  ALN <- .align_features_labels(features_list, labels)
  F_list <- ALN$features
  Lbl    <- ALN$labels
  attr(Lbl, "label_end_dates") <- endpoints
  Px     <- if (data.table::is.data.table(prices)) data.table::copy(prices) else data.table::as.data.table(prices)
  Px     <- Px[Px$Date %in% ALN$dates, c("Date", ALN$symbols), with = FALSE]

  # Enumerate WF windows
  WIN <- .wf_enumerate_windows(ALN$dates, schedule$is, schedule$oos, schedule$step)
  if (!is.null(max_windows) && nrow(WIN) > max_windows) {
    WIN <- WIN[seq_len(max_windows)]
  }

  # Expand grid
  CFG <- .expand_grid_list(grid)
  out <- data.table::data.table()
  if (!nrow(CFG) || !nrow(WIN)) return(out)

  # Precompute raw scores (pooled) per feature -> then combine (mean)
  #  wrap each feature panel in a list()
  scores_per_feat <- lapply(F_list, function(FX) {
    roll_fit_predict(list(FX), Lbl, fit_fn, predict_fn,
                     is_periods = schedule$is, oos_periods = schedule$oos, step = schedule$step)
  })

  # Combine scores: simple mean across features
  S <- data.table::data.table(Date = ALN$dates)
  for (sym in ALN$symbols) {
    mat <- do.call(cbind, lapply(scores_per_feat, function(sc) as.numeric(sc[[sym]])))
    S[[sym]] <- rowMeans(mat, na.rm = TRUE)
  }

  # For each config, transform/select/weight once; then slice by windows for metrics
  for (i in seq_len(nrow(CFG))) {
    cfg <- CFG[i]
    Sx <- data.table::copy(S)

    # transform
    trf <- as.character(cfg$transform)
    if (!is.na(trf) && trf != "none") Sx <- transform_scores(Sx, trf)

    # selection
    top_k <- as.integer(cfg$top_k)
    if ("max_per_group" %in% names(cfg)) {
      mask <- select_top_k_scores_by_group(Sx, k = top_k, group_map = group_map,
                                           max_per_group = cfg$max_per_group)
    } else {
      mask <- select_top_k_scores(Sx, k = top_k)
    }
    Ssel <- data.table::copy(Sx)
    syms <- ALN$symbols
    for (nm in syms) Ssel[[nm]][!mask[[nm]]] <- NA_real_

    # weighting
    method <- as.character(cfg$method)
    temp   <- if ("temperature" %in% names(cfg)) as.numeric(cfg$temperature) else 12
    W0 <- weight_from_scores(Ssel, method = method, temperature = temp)
    W  <- cap_exposure(W0, caps = caps, group_map = group_map, renorm = TRUE)

    # Costs are post-processed by portfolio_returns on the same full dated path.
    # Slice afterwards so window boundaries do not invent repeated deployment.

    net_all <- portfolio_returns(W, Px, cost_bps)
    # Per-window metrics
    rows <- vector("list", nrow(WIN))
    for (w in seq_len(nrow(WIN))) {
      rng <- WIN[w]
      oos_dates <- ALN$dates[rng$oos_start:rng$oos_end]
      # Select the actual net-return intervals for this window.
      {
        rets <- net_all[net_all$Date %in% oos_dates]
        # Compute metrics from the net series.
        mu <- mean(rets$ret, na.rm = TRUE) * freq
        sd <- stats::sd(rets$ret, na.rm = TRUE) * sqrt(freq)
        sharpe <- if (is.finite(sd) && sd > 0) mu / sd else NA_real_
        ics <- ic_series(S[S$Date %in% oos_dates], Lbl[Lbl$Date %in% oos_dates], method = ic_method)
        ic_mean <- mean(ics$IC, na.rm = TRUE)
        rows[[w]] <- data.table::data.table(ic = ic_mean, ann_return = mu, sharpe = sharpe)
      }
    }
    M <- data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)

    result <- data.table::data.table(
      top_k       = top_k,
      temperature = temp,
      method      = method,
      transform   = trf,
      n_windows   = nrow(M),
      ic_median   = stats::median(M$ic, na.rm = TRUE),
      ic_mean     = base::mean(M$ic, na.rm = TRUE),
      annret_med  = stats::median(M$ann_return, na.rm = TRUE),
      annret_mean = base::mean(M$ann_return, na.rm = TRUE),
      sharpe_med  = stats::median(M$sharpe, na.rm = TRUE),
      sharpe_mean = base::mean(M$sharpe, na.rm = TRUE)
    )
    if ("max_per_group" %in% names(cfg))
      result[["max_per_group"]] <- as.integer(cfg$max_per_group)
    out <- rbind(out, result, fill = TRUE)
  }

  data.table::setorder(out, -sharpe_med, -annret_med)
  out
}





