# Calendar decisions use information available on the current observation.
.pt_schedule <- function(dates, every = "each") {
  .pt_check_dates(dates, "schedule")
  n <- length(dates)
  if (inherits(every, "Date")) {
    .pt_check_dates(every, "requested schedule")
    if (any(!every %in% dates)) stop("Explicit schedule dates must occur in the price data.")
    return(dates %in% every)
  }
  if (is.numeric(every)) {
    k <- .pt_integer(every, "schedule interval", 1L)
    return((seq_len(n) - 1L) %% k == 0L)
  }
  if (!is.character(every) || length(every) != 1L)
    stop("Use each, weekly, monthly, quarterly, yearly, a positive row interval, or explicit Date values.")
  key <- switch(every,
    each = seq_len(n), daily = seq_len(n),
    weekly = as.character(as.Date(cut(dates, "weeks"))),
    monthly = format(dates, "%Y-%m"),
    quarterly = paste(format(dates, "%Y"), (as.integer(format(dates,"%m"))-1L)%/%3L),
    yearly = format(dates, "%Y"),
    stop("Unknown schedule: ", every))
  !duplicated(key)
}

.pt_check_covariance <- function(C, symbols = NULL) {
  if (!is.matrix(C) || !is.numeric(C) || nrow(C) != ncol(C) || !nrow(C) || any(!is.finite(C)))
    stop("Covariance must be a nonempty finite numeric square matrix.")
  if (is.null(rownames(C)) || is.null(colnames(C)) || anyDuplicated(rownames(C)) ||
      !identical(rownames(C), colnames(C))) stop("Covariance needs identical, unique asset names on both dimensions.")
  if (!is.null(symbols)) {
    if (!all(symbols %in% colnames(C))) stop("Covariance is missing selected asset names.")
    C <- C[symbols, symbols, drop = FALSE]
  }
  scale <- max(abs(C))
  if (scale <= 0 || any(diag(C) <= 0)) stop("Covariance must have positive asset variances.")
  if (max(abs(C-t(C))) > 1e-8*scale) stop("Covariance is not symmetric.")
  C <- (C+t(C))/2
  if (min(eigen(C/scale, symmetric=TRUE, only.values=TRUE)$values) < -1e-8)
    stop("Covariance is not positive semidefinite.")
  C
}

#' Declare dated covariance forecasts from another model
#'
#' @param covariance A list of named covariance matrices or an asset by asset
#'   by date array. Units are squared returns, consistently across matrices.
#' @param dates Dates when each estimate became available, in increasing order.
#' @param fitted_through Last observation used to estimate parameters for each
#'   forecast. Defaults to dates; must never be later than its availability date.
#' @return A covariance_forecasts object with dates, matrices and provenance.
#' @details The caller is responsible for truthful availability declarations.
#'   This adapter does not turn full-sample fitted covariances into causal forecasts.
#'   Weighting uses the latest available matrix, carrying it until the next update.
#' @export
#' @examples
#' stocks <- c("A", "B")
#' covariance <- matrix(c(0.04, 0.01, 0.01, 0.09), nrow = 2,
#'                      dimnames = list(stocks, stocks))
#' # Friday's estimate becomes available on Monday.
#' forecasts <- as_covariance_forecasts(
#'   list(covariance), dates = as.Date("2024-01-08"),
#'   fitted_through = as.Date("2024-01-05")
#' )
#' forecasts$dates
#' forecasts$matrices[[1]]
as_covariance_forecasts <- function(covariance, dates, fitted_through = dates) {
  .pt_check_dates(dates, "covariance forecast")
  if (is.array(covariance) && length(dim(covariance)) == 3L) {
    covariance <- lapply(seq_len(dim(covariance)[3L]), function(i)
      matrix(covariance[,,i], nrow=dim(covariance)[1L],
             dimnames=dimnames(covariance)[1:2]))
  }
  if (!is.list(covariance) || length(covariance) != length(dates))
    stop("Supply one covariance matrix for each availability date.")
  if (!inherits(fitted_through,"Date") || length(fitted_through)!=length(dates) ||
      anyNA(fitted_through) || any(fitted_through > dates))
    stop("fitted_through must be Date values no later than forecast availability.")
  covariance <- lapply(covariance, .pt_check_covariance)
  if (length(covariance)) {
    symbols <- colnames(covariance[[1L]])
    covariance <- lapply(covariance, function(C) {
      if (!setequal(colnames(C), symbols)) stop("Forecast matrices must cover the same asset universe.")
      C[symbols,symbols,drop=FALSE]
    })
  }
  structure(list(dates=dates, matrices=covariance, fitted_through=fitted_through,
                 method="supplied", horizon_periods=1L), class="covariance_forecasts")
}

#' Forecast covariance using historical returns or an rmgarch specification
#'
#' @param prices Wide Date plus positive finite asset prices on an increasing grid.
#' @param model NULL for historical sample covariance, or an rmgarch DCCspec or
#'   goGARCHspec object. Other families require an explicit external adapter.
#' @param lookback_periods Number of observed returns used at each fit, at least
#'   two for sample covariance and at least 100 for rmgarch models.
#' @param refit_every Parameter re-estimation schedule: each, weekly, monthly,
#'   quarterly, yearly, a positive observation interval, or explicit Date values.
#' @param forecast_every Forecast output schedule, using the same choices.
#' @param return_type Arithmetic simple returns (default) or log returns.
#' @param fit_control Named options passed to the rmgarch fitting function,
#'   such as solver, solver.control and fit.control. Data/spec/out.sample are reserved.
#'   GO-GARCH stops when FastICA reports non-convergence, even if matrices
#'   were returned. For FastICA, fit_control = list(stabilization = TRUE)
#'   requests stabilization. Check the fit before interpreting the forecast.
#' @param forecast_control Named options passed to its forecast function;
#'   fit, n.ahead and n.roll are reserved. External regressors need explicit care.
#' @return A covariance_forecasts object. Date means information available at
#'   that observation's close; each estimate is for the following one-observation
#'   return, not for an aggregated monthly holding period. Includes actual fit dates.
#' @details Calendar schedules use the first available observation of each
#'   calendar period. The first fit starts when sufficient history exists,
#'   regardless of the next scheduled refit. Sample estimates are constant
#'   between refits. DCC/GO-GARCH parameters are fixed between refits, while
#'   rolling forecasts update using observations available at each origin.
#'   The backend receives explicitly held-out observations via out.sample;
#'   they are excluded from parameter estimation. Model failures stop with the
#'   fit date; there is no silent model substitution. Use trade_delay=1 in
#'   run_backtest() to execute close-based decisions at the next supplied close.
#' @seealso [weight_by_minimum_variance()], [weight_by_maximum_diversification()]
#' @examples
#' data(sample_prices_weekly)
#' # The first six simulated stocks over 30 weekly closes
#' prices <- as.data.frame(sample_prices_weekly)[1:30, 1:7]
#'
#' # At each close, use the last 26 returns to estimate next week's covariance.
#' covariance_forecasts <- forecast_covariance(prices, lookback_periods = 26)
#' covariance_forecasts$dates
#' # The first estimate is available at the 27th close.
#' covariance_forecasts$matrices[[1]]
#' @export
forecast_covariance <- function(prices, model = NULL, lookback_periods = 52L,
                                refit_every = "each", forecast_every = "each",
                                return_type = c("simple","log"),
                                fit_control = list(), forecast_control = list()) {
  return_type <- match.arg(return_type)
  lookback_periods <- .pt_integer(lookback_periods,"lookback_periods",2L)
  P <- as.data.frame(prices)
  .pt_check_dates(P$Date,"prices")
  symbols <- setdiff(names(P),"Date")
  if (!length(symbols) || anyDuplicated(names(P))) stop("Unique asset columns are required.")
  Q <- as.matrix(P[symbols])
  if (!is.numeric(Q) || any(!is.finite(Q) | Q<=0)) stop("Prices must be positive finite numbers.")
  n <- nrow(Q)
  wanted <- which(.pt_schedule(P$Date,forecast_every))
  refits <- which(.pt_schedule(P$Date,refit_every))
  first <- lookback_periods+1L
  kind <- if (is.null(model)) "sample" else if (inherits(model,"DCCspec")) "dcc" else if (inherits(model,"goGARCHspec")) "gogarch" else
    stop("Automatic integration supports DCCspec and goGARCHspec. Use as_covariance_forecasts() for another verified forecast source.")
  if (kind!="sample") {
    if (!requireNamespace("rmgarch",quietly=TRUE) || !requireNamespace("xts",quietly=TRUE))
      stop("Install optional rmgarch and xts packages to use this model.")
    if (lookback_periods<100L) stop("rmgarch fitting requires at least 100 return observations.")
  }
  .pt_model_options(fit_control,c("spec","data","out.sample"),"fit_control")
  .pt_model_options(forecast_control,c("fit","n.ahead","n.roll"),"forecast_control")
  wanted <- wanted[wanted>=first]
  if (first>n || !length(wanted)) {
    out <- as_covariance_forecasts(list(),as.Date(character()))
    out$method <- kind; out$return_type <- return_type
    out$refit_dates <- as.Date(character())
    return(out)
  }
  R <- if(return_type=="log") log(Q[-1L,,drop=FALSE]/Q[-n,,drop=FALSE]) else Q[-1L,,drop=FALSE]/Q[-n,,drop=FALSE]-1
  refits <- sort(unique(c(first,refits[refits>=first & refits<=max(wanted)])))
  estimates <- vector("list",length(wanted)); fits <- rep(as.Date(NA),length(wanted))
  actual_refits <- as.Date(character())
  for (b in seq_along(refits)) {
    origin <- refits[b]
    end <- if(b<length(refits)) refits[b+1L]-1L else max(wanted)
    ids <- which(wanted>=origin & wanted<=end)
    if (!length(ids)) next
    end <- max(wanted[ids])
    start_return <- origin-lookback_periods
    train_end <- origin-1L
    actual_refits <- c(actual_refits,P$Date[origin])
    block <- tryCatch({
      if (kind=="sample") {
        C <- stats::cov(R[start_return:train_end,,drop=FALSE])
        rep(list(C),length(ids))
      } else {
        data <- xts::xts(R[start_return:(end-1L),,drop=FALSE],order.by=P$Date[(start_return+1L):end])
        fit_fn <- if(kind=="dcc") rmgarch::dccfit else rmgarch::gogarchfit
        forecast_fn <- if(kind=="dcc") rmgarch::dccforecast else rmgarch::gogarchforecast
        defaults <- if(kind=="dcc") list(fit.control=list(eval.se=FALSE)) else list()
        options <- utils::modifyList(defaults,fit_control)
        args <- c(list(spec=model,data=data,out.sample=end-origin),options)
        fit <- if (kind == "gogarch") .pt_fit_gogarch(fit_fn, args) else do.call(fit_fn, args)
        .pt_check_mgarch_fit(fit,kind)
        forecast <- do.call(forecast_fn,c(list(fit=fit,n.ahead=1L,n.roll=end-origin),forecast_control))
        matrices <- rmgarch::rcov(forecast)
        if(!is.list(matrices) || length(matrices)!=end-origin+1L)
          stop("Unexpected rmgarch covariance forecast shape.")
        lapply(wanted[ids]-origin+1L,function(j) {
          C <- matrices[[j]][,,1L,drop=FALSE]
          matrix(C,nrow=length(symbols),dimnames=list(symbols,symbols))
        })
      }
    },error=function(e) stop("Covariance fit at ",P$Date[origin]," failed: ",conditionMessage(e),call.=FALSE))
    estimates[ids] <- block; fits[ids] <- P$Date[origin]
  }
  out <- as_covariance_forecasts(estimates,P$Date[wanted],fits)
  out$method <- kind; out$return_type <- return_type
  out$refit_dates <- actual_refits
  out$lookback_periods <- lookback_periods
  out
}

.pt_model_options <- function(x, reserved, label) {
  if(!is.list(x) || (length(x) && (is.null(names(x)) || any(!nzchar(names(x))) || anyDuplicated(names(x)))))
    stop(label," must be a named list.")
  if(any(names(x)%in%reserved)) stop(label," cannot override ",paste(reserved,collapse=", "),".")
}

# The FastICA backend can print a failure and still return matrices.
.pt_fit_gogarch <- function(fit_fn, args) {
  output <- utils::capture.output(fit <- do.call(fit_fn, args))
  failed <- grep("no convergence after|did not converge|failed to converge",
                 output, ignore.case = TRUE, value = TRUE)
  if (length(failed))
    stop("GO-GARCH ICA fit failed: ", trimws(failed[1L]), call. = FALSE)
  if (length(output)) cat(output, sep = "\n")
  fit
}

.pt_check_mgarch_fit <- function(fit,kind) {
  expected <- if(kind=="dcc") "DCCfit" else "goGARCHfit"
  if(!inherits(fit,expected)) stop("Backend did not return a converged ",expected," object.")
  mfit <- methods::slot(fit,"mfit")
  if(!is.null(mfit$convergence) && any(mfit$convergence!=0)) stop("Multivariate optimisation did not converge.")
  if(!is.null(mfit$ufit)) {
    converged <- vapply(methods::slot(mfit$ufit,"fit"),function(x) methods::slot(x,"fit")$convergence==0,logical(1))
    if(!all(converged)) stop("Univariate GARCH optimisation did not converge.")
  }
}

#' Minimum-variance portfolio weights
#'
#' @param selected_df Selection table with Date and asset columns; binary or a
#'   common fractional exposure per row. Zero rows mean cash.
#' @param prices_df Optional historical price panel, used when covariance is NULL.
#' @param covariance Dated covariance_forecasts, or a single named covariance
#'   matrix declared by the caller to be available for every selection date.
#' @param lookback_periods Historical return observations when prices are supplied.
#' @param max_per_symbol Scalar or named vector of maximum final asset weights.
#'   Unspecified names have cap one. Infeasible full allocation raises an error.
#' @param regularization Nonnegative ridge added to the covariance diagonal as
#'   a fraction of mean asset variance (default 1e-8). Zero requests no ridge.
#' @param on_failure "error" (default) or "cash" with a warning and diagnostics.
#' @return A dated weight table with allocation_diagnostics attribute. Insufficient
#'   covariance history or an empty selection leaves zero asset targets.
#' @details Uses a convex quadratic programme with nonnegative weights, a fixed
#'   total exposure and upper bounds inside the optimisation. It does not clamp
#'   weights afterwards. Latest available covariances are carried until updated.
#'   The historical-price route uses simple returns; forecast_covariance() can
#'   also explicitly generate log-return covariance estimates.
#' @seealso [forecast_covariance()], [weight_by_maximum_diversification()]
#' @examples
#' data(sample_prices_weekly)
#' # The first six simulated stocks over 30 weekly closes
#' prices <- as.data.frame(sample_prices_weekly)[1:30, 1:7]
#' if (requireNamespace("quadprog", quietly = TRUE)) {
#'   momentum <- calc_momentum(prices, lookback = 12)
#'   leaders <- filter_top_n(momentum, n = 3)
#'   covariance_forecasts <- forecast_covariance(prices, lookback_periods = 26)
#'
#'   # Minimise the estimated variance of the three momentum leaders.
#'   minimum_variance <- weight_by_minimum_variance(
#'     leaders, covariance = covariance_forecasts
#'   )
#'   tail(minimum_variance, 4)
#' }
#' @export
weight_by_minimum_variance <- function(selected_df, prices_df = NULL, covariance = NULL,
                                       lookback_periods = 52L, max_per_symbol = 1,
                                       regularization = 1e-8, on_failure = c("error","cash")) {
  .pt_covariance_weights(selected_df,prices_df,covariance,lookback_periods,max_per_symbol,
                          regularization,match.arg(on_failure),"minimum_variance")
}

#' Maximum-diversification portfolio weights
#'
#' @inheritParams weight_by_minimum_variance
#' @return A dated weight table with allocation_diagnostics attribute.
#' @details Maximises weighted average asset volatility divided by portfolio
#'   volatility under long-only and final asset-cap constraints. With y proportional
#'   to w, solve min y'C y subject to sigma'y=1, y>=0 and y_i<=cap_i*sum(y).
#'   Normalising y gives the portfolio. C includes the declared diagonal ridge.
#'   This uses the full covariance, unlike the historical max_div alias.
#' @seealso [forecast_covariance()], [weight_by_minimum_variance()]
#' @examples
#' data(sample_prices_weekly)
#' # The first six simulated stocks over 30 weekly closes
#' prices <- as.data.frame(sample_prices_weekly)[1:30, 1:7]
#' if (requireNamespace("quadprog", quietly = TRUE)) {
#'   momentum <- calc_momentum(prices, lookback = 12)
#'   leaders <- filter_top_n(momentum, n = 3)
#'   covariance_forecasts <- forecast_covariance(prices, lookback_periods = 26)
#'
#'   # Compare the same stocks on the last date using the same forecasts.
#'   diversified <- weight_by_maximum_diversification(
#'     leaders, covariance = covariance_forecasts
#'   )
#'   minimum_variance <- weight_by_minimum_variance(
#'     leaders, covariance = covariance_forecasts
#'   )
#'   list(maximum_diversification = tail(diversified, 1),
#'        minimum_variance = tail(minimum_variance, 1))
#' }
#' @export
weight_by_maximum_diversification <- function(selected_df, prices_df = NULL, covariance = NULL,
                                              lookback_periods = 52L, max_per_symbol = 1,
                                              regularization = 1e-8, on_failure = c("error","cash")) {
  .pt_covariance_weights(selected_df,prices_df,covariance,lookback_periods,max_per_symbol,
                          regularization,match.arg(on_failure),"maximum_diversification")
}

.pt_covariance_weights <- function(selected, prices, covariance, lookback, cap, ridge, failure, method) {
  if(!requireNamespace("quadprog",quietly=TRUE)) stop("Install the optional quadprog package for covariance-based optimisation.")
  S <- as.data.frame(selected)
  validate_selection_data(S,method); .pt_check_dates(S$Date,"selection")
  exposure <- .pt_selection_exposure(S)
  symbols <- setdiff(names(S),"Date")
  if(!is.numeric(ridge) || length(ridge)!=1L || !is.finite(ridge) || ridge<0) stop("regularization must be finite and nonnegative.")
  if(is.null(covariance)) {
    if(is.null(prices)) stop("Supply prices_df or covariance.")
    covariance <- forecast_covariance(prices,lookback_periods=lookback)
  }
  constant <- is.matrix(covariance)
  if(constant) covariance <- .pt_check_covariance(covariance)
  else {
    if(!inherits(covariance,"covariance_forecasts")) stop("Use a named covariance matrix or as_covariance_forecasts().")
    # Revalidate caller-edited metadata; no future information is selected.
    checked <- as_covariance_forecasts(covariance$matrices,covariance$dates,covariance$fitted_through)
    covariance <- checked
  }
  caps <- setNames(rep(1,length(symbols)),symbols)
  if(!is.numeric(cap) || !length(cap) || any(!is.finite(cap) | cap<0 | cap>1)) stop("Asset caps must be finite fractions in [0,1].")
  if(!is.null(names(cap))) {
    if(anyDuplicated(names(cap)) || any(!names(cap)%in%symbols)) stop("Named caps must match unique selection symbols.")
    caps[names(cap)] <- cap
  } else if(length(cap)==1L) caps[] <- cap
  else stop("Use a scalar or named vector of asset caps.")
  W <- data.table::data.table(Date=S$Date)
  for(s in symbols) W[[s]] <- numeric(nrow(S))
  diagnostics <- data.frame(Date=S$Date,status=rep("cash",nrow(S)),
                             covariance_date=rep(as.Date(NA),nrow(S)),regularization=rep(ridge,nrow(S)),
                             message=rep("",nrow(S)))
  idx <- if(constant) rep(1L,nrow(S)) else findInterval(as.numeric(S$Date),as.numeric(covariance$dates))
  for(i in seq_len(nrow(S))) {
    if(exposure[i]==0) next
    if(idx[i]==0L) { diagnostics$status[i]<-"warmup"; next }
    keep <- symbols[as.numeric(S[i,symbols])>0]
    if(!constant) diagnostics$covariance_date[i] <- covariance$dates[idx[i]]
    attempt <- tryCatch({
      C <- .pt_check_covariance(if(constant) covariance else covariance$matrices[[idx[i]]],keep)
      u <- pmin(1,caps[keep]/exposure[i])
      .pt_optimise_covariance(C,u,ridge,method)*exposure[i]
    },error=function(e)e)
    if(inherits(attempt,"error")) {
      message <- paste(method,"at",S$Date[i],conditionMessage(attempt))
      if(failure=="error") stop(message,call.=FALSE)
      warning(message,"; holding cash targets.",call.=FALSE)
      diagnostics$status[i] <- "failed_cash"; diagnostics$message[i] <- conditionMessage(attempt)
    } else {
      for(j in seq_along(keep)) W[[keep[j]]][i] <- attempt[j]
      diagnostics$status[i] <- "allocated"
    }
  }
  attr(W,"allocation_diagnostics") <- diagnostics
  attr(W,"allocation_method") <- method
  W
}

.pt_optimise_covariance <- function(C,caps,ridge,method) {
  n <- nrow(C)
  if(sum(caps)<1-1e-10) stop("Asset caps cannot accommodate the requested exposure.")
  C <- C/mean(diag(C))
  diag(C) <- diag(C)+ridge
  if(min(eigen(C,symmetric=TRUE,only.values=TRUE)$values)<=0) stop("Covariance is not positive definite; use a declared positive regularization.")
  if(n==1L) return(1)
  if(method=="minimum_variance") {
    fit <- quadprog::solve.QP(2*C,rep(0,n),cbind(rep(1,n),diag(n),-diag(n)),
                               c(1,rep(0,n),-caps),meq=1L)
    w <- fit$solution
  } else {
    sigma <- sqrt(diag(C))
    A <- cbind(sigma,diag(n),matrix(rep(caps,each=n),nrow=n)-diag(n))
    fit <- quadprog::solve.QP(2*C,rep(0,n),A,c(1,rep(0,2*n)),meq=1L)
    w <- fit$solution/sum(fit$solution)
  }
  if(any(!is.finite(w)) || min(w) < -1e-8 || abs(sum(w)-1)>1e-8 || any(w>caps+1e-8))
    stop("Optimiser returned weights outside the declared constraints.")
  w[abs(w)<1e-12] <- 0
  w
}
