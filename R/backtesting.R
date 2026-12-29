# backtesting.R
# Core backtesting engine for portfolio strategies
# Designed for extensibility and simplicity

#library(data.table)

###############################################################################
# MAIN BACKTESTING FUNCTION
###############################################################################
#' Run Portfolio Backtest
#'
#' @description
#' Main backtesting engine that simulates portfolio performance over time.
#' Tracks whole shares and residual cash, with optional execution costs.
#' Defaults retain trading on every supplied row at its supplied prices, with
#' zero costs and no decision lag. Calendar rebalancing holds actual shares
#' between trades while valuing them on every supplied price row.
#'
#' @param prices Price data (data.frame with Date column)
#' @param weights Weight matrix from weighting functions
#' @param initial_capital Starting capital (default: 100000)
#' @param name Strategy name for reporting
#' @param verbose Print progress messages (default: FALSE)
#' @param stop_loss Optional stop loss percentage as decimal
#' @param stop_monitoring_prices Optional daily prices for stop monitoring
#' @param rebalance Decision schedule: each (default), daily, weekly, monthly,
#'   quarterly, yearly, a positive observation interval, or explicit Date values.
#'   Calendar decisions occur on the first observed date of each period.
#' @param commission_bps Commission in basis points of absolute executed notional,
#'   paid on purchases and sales (including stop exits); default zero.
#' @param slippage_bps Adverse fill-price adjustment in basis points: purchases
#'   above the supplied quote, sales below it; default zero.
#' @param trade_delay Nonnegative number of supplied observations between a
#'   scheduled weight decision and its execution; default zero. One executes
#'   close-based decisions at the next supplied close. Final unfillable decisions
#'   are discarded. Do not also lag the same decision unless that is intended.
#' @param cash_rate Effective annual fraction earned on cash, or a data frame
#'   with strictly increasing Date and numeric Rate. Each rate applies from
#'   that date forward, including warmup. Supply a rate by the first valuation.
#'   Interest compounds over actual calendar days divided by 365.25 and is
#'   credited before trades. A stop sale earns interest from its execution date.
#' @param metrics FALSE keeps the compact report. TRUE stores the expanded
#'   [backtest_metrics()] output in result$metrics and displays it when printed.
#'   A named list of reporting options also enables it, e.g.
#'   metrics = list(risk_free_rate = 0.03, benchmark = sample_benchmark).
#'   Supply daily_prices to backtest_metrics after the simulation.
#' @param max_turnover Optional maximum fraction of pre-trade equity to
#'   reallocate at each scheduled execution. NULL (default) applies no limit.
#'   Use 0 to block scheduled trades or 0.20 to allow up to 20 percent,
#'   including the initial purchase and moves to cash. A sale of 20 percent
#'   followed by a purchase of 20 percent uses 20 percent of this allowance.
#' @details Model fitting, forecasting and trade scheduling are independent.
#'   Rebalancing adjusts existing holdings only as needed. A scheduled zero
#'   target requests liquidation, which can take several rebalances under
#'   a turnover limit. Other weight rows are ignored. Cash earns zero by default.
#'   Sales precede purchases in asset-column order.
#'   Targets use pre-trade equity and whole shares. With costs, purchases are
#'   reduced to affordable quantities, so realised allocations may miss targets
#'   and depend on column order. Slippage is included in fills, never deducted a
#'   second time; commission is deducted from cash at each fill. Stop exits use
#'   the same charges. These are proportional costs, not a market-impact,
#'   liquidity, tax or live-execution model.
#'   The limit uses actual holdings at execution, after any stop sales.
#'   It divides the larger of purchases and sales at quoted prices by equity
#'   immediately before the scheduled trades. Stops are separate and remain
#'   unrestricted. Commission and adverse slippage affect cash separately.
#'   When necessary, orders are scaled proportionally and rounded to whole
#'   shares. Remaining units are assigned by largest fractional remainder
#'   within the scaled buy and sell budgets, breaking ties in column order.
#'   Unused allowance expires. If one share exceeds the budget it cannot trade.
#'   Use [cap_turnover()] to limit a target sequence before combining strategies.
#'   Results expose execution settings, decision/execution dates, a cost ledger
#'   and transaction-level quote, fill, commission, slippage and cash change.
#'   The first elapsed return absorbs any initial execution cost. Total
#'   return and drawdown include it even with just one valuation. Stop costs between valuations
#'   appear in the next valuation row, retaining actual dates in transactions.

#'
#' @return A backtest_result. Its rebalance_turnover table records each
#'   scheduled execution date and decision date, PreTradeEquity, desired
#'   one-way turnover before the limit (Requested), BuyValue and SellValue
#'   at quotes, the actual fraction (Turnover), and whether the limit scaled
#'   the orders (Limited). It excludes separate stop orders. For two-sided
#'   trading totals including stops see [backtest_metrics()].
#' @export
#' @examples
#' data("sample_prices_weekly")
#' momentum <- calc_momentum(sample_prices_weekly, lookback = 12)
#' selected <- filter_top_n(momentum, n = 10)
#' weights <- weight_equally(selected)
#' result <- run_backtest(sample_prices_weekly, weights)
#' limited <- run_backtest(sample_prices_weekly, weights,
#'                         rebalance = "monthly", trade_delay = 1,
#'                         max_turnover = 0.20)
#' head(limited$rebalance_turnover)
run_backtest <- function(prices, weights, initial_capital = 100000,
                         name = "Strategy", verbose = FALSE,
                         stop_loss = NULL, stop_monitoring_prices = NULL,
                         rebalance = "each", commission_bps = 0, slippage_bps = 0,
                         trade_delay = 0L, cash_rate = 0, metrics = FALSE,
                         max_turnover = NULL) {
  # Run a backtest given prices and pre-calculated weights
  #
  # This is the core backtesting engine that simulates portfolio performance over time.
  # It handles position management, cash tracking, transaction recording, and now includes
  # optional stop loss functionality for risk management.
  #
  # Args:
  #   prices (DataFrame): Price data with Date column and symbol columns
  #                       Should match the frequency of your strategy (daily, weekly, etc.)
  #   weights (DataFrame): Weight allocations with same structure as prices
  #                        Values should sum to 1 for fully invested, 0 for cash
  #   initial_capital (numeric): Starting portfolio value (default: 100000)
  #   name (string): Strategy name for identification (default: "Strategy")
  #   verbose (logical): Print progress information (default: FALSE)
  #   stop_loss (numeric): Optional stop loss as decimal (e.g., 0.15 for 15% stop loss)
  #                        Set to NULL to disable (default: NULL)
  #   stop_monitoring_prices (DataFrame): Daily prices for stop loss monitoring
  #                                      Required if stop_loss is set
  #                                      Must include all symbols in prices
  #                                      Must cover the full backtest period
  #
  # Returns:
  #   list: Backtest results object with class "backtest_result" containing:
  #     - positions: DataFrame of shares held each period
  #     - portfolio_values: Vector of portfolio values over time
  #     - transactions: DataFrame of all trades executed
  #     - returns: Period returns
  #     - stop_loss_trades: Count of positions exited via stop loss
  #     - Comprehensive performance metrics and metadata
  #
  # Stop Loss Behavior:
  #   - Monitors positions daily between rebalance dates
  #   - Triggers when position falls below entry price by stop_loss percentage
  #   - Exits to cash immediately upon trigger
  #   - Prevents re-entry until next rebalance period
  #   - Records stop loss transactions separately for analysis
  #
  # Note:
  #   - Backward compatible: works exactly as before when stop_loss = NULL
  #   - Stop losses are checked on all dates in stop_monitoring_prices between rebalances
  #   - Entry price is set when position is established or increased
  # Validate inputs
  panels <- validate_backtest_inputs(prices, weights, initial_capital, return_panels = TRUE)
  if (!is.null(max_turnover)) .pt_check_turnover(max_turnover)
  cash_curve <- .pt_cash_curve(cash_rate, prices$Date)
  if (is.list(metrics)) {
    if ("daily_prices" %in% names(metrics)) stop("Supply daily_prices to backtest_metrics() after the backtest.")
    allowed <- setdiff(names(formals(backtest_metrics)), c("result", "daily_prices"))
    if (length(metrics) && (is.null(names(metrics)) || anyDuplicated(names(metrics)) ||
        !all(names(metrics) %in% allowed))) stop("Use named backtest_metrics options.")
  } else if (!is.logical(metrics) || length(metrics) != 1L || is.na(metrics)) {
    stop("metrics must be TRUE, FALSE or a named list of reporting options.")
  }
  commission <- .pt_cost_rate(commission_bps)
  slippage <- .pt_cost_rate(slippage_bps)
  if (commission >= 1 || slippage >= 1) stop("Commission and slippage must each be below 10000 bps.")
  trade_delay <- .pt_integer(trade_delay, "trade_delay")
  decisions <- which(.pt_schedule(prices$Date, rebalance))
  executions <- decisions + trade_delay
  kept <- executions <= nrow(prices)
  source_row <- rep(NA_integer_, nrow(prices))
  source_row[executions[kept]] <- decisions[kept]
  charged <- commission > 0 || slippage > 0

  # NEW: Validate stop loss inputs
  if (!is.null(stop_loss)) {
    if (is.null(stop_monitoring_prices)) {
      stop("stop_monitoring_prices required when stop_loss is set")
    }
    if (!is.numeric(stop_loss) || length(stop_loss) != 1L || !is.finite(stop_loss) || stop_loss <= 0 || stop_loss >= 1) {
      stop("stop_loss must be between 0 and 1")
    }
    if (verbose) {
      cat(sprintf("  Stop loss enabled: %.1f%%\n", stop_loss * 100))
    }
  }

  # Convert to data.table for efficiency
  prices <- data.table::as.data.table(data.table::copy(prices))
  weights <- data.table::as.data.table(data.table::copy(weights))
  if (!is.null(stop_monitoring_prices)) {
    stop_monitoring_prices <- data.table::as.data.table(data.table::copy(stop_monitoring_prices))
    .pt_check_dates(stop_monitoring_prices$Date,"stop monitoring")
    if (!all(setdiff(names(prices),"Date") %in% names(stop_monitoring_prices)))
      stop("Stop monitoring prices must contain all traded assets.")
    monitor_values <- as.matrix(as.data.frame(stop_monitoring_prices)[setdiff(names(prices),"Date")])
    if (!is.numeric(monitor_values) || any(!is.finite(monitor_values) | monitor_values <= 0))
      stop("Stop monitoring prices must be finite and positive.")
  }

  # Get symbol columns
  symbol_cols <- setdiff(names(prices), "Date")
  n_periods <- nrow(prices)

  # AUTO-DETECT WARMUP PERIOD (unchanged)
  weight_sums <- rowSums(panels$weights, na.rm = TRUE)
  first_trade_idx <- which(weight_sums > 0)[1]

  if (is.na(first_trade_idx)) {
    warning("No trades found in strategy!")
    first_trade_idx <- 1
  }

  warmup_periods <- first_trade_idx - 1

  if (verbose) {
    cat(sprintf("Running backtest '%s' with %d symbols over %d periods\n",
                name, length(symbol_cols), n_periods))
    if (warmup_periods > 0) {
      cat(sprintf("  Detected %d warmup periods (no trading)\n", warmup_periods))
    }
  }

  # Initialize result storage
  positions <- data.table(Date = prices$Date)
  # Create all share columns once, allowing data.table to grow for wide portfolios.
  positions[, (symbol_cols) := 0.0]
  portfolio_values <- numeric(n_periods)
  cash <- numeric(n_periods)
  cash_interest <- numeric(n_periods)
  pre_trade <- requested <- buy_value <- sell_value <- numeric(n_periods)
  limited <- logical(n_periods)
  growth_at_last_event <- 0
  if (!is.null(cash_curve)) growth_at_last_event <- cash_curve(prices$Date[1L])
  first_fill_equity <- NULL
  credit_interest <- function(event_date) {
    growth <- cash_curve(event_date)
    credit <- current_cash * expm1(growth - growth_at_last_event)
    if (!is.finite(credit)) stop("Non-finite cash interest at ", event_date)
    current_cash <<- current_cash + credit
    cash_interest[i] <<- cash_interest[i] + credit
    growth_at_last_event <<- growth
  }
  transactions <- list()
  commissions_by_date <- slippage_by_date <- numeric(n_periods)

  # NEW: Track entry prices and stop status
  entry_prices <- rep(NA_real_, length(symbol_cols))
  names(entry_prices) <- symbol_cols
  position_stopped <- rep(FALSE, length(symbol_cols))
  names(position_stopped) <- symbol_cols

  # Initialize portfolio
  current_shares <- rep(0, length(symbol_cols))
  names(current_shares) <- symbol_cols
  current_cash <- initial_capital

  # Main backtest loop
  for (i in 1:n_periods) {
    date <- prices$Date[i]
    current_prices <- panels$prices[i, ]
    decision_row <- source_row[i]
    scheduled <- !is.na(decision_row)
    target_weights <- if (scheduled) panels$weights[decision_row, ] else rep(0,length(symbol_cols))
    decision_date <- if (scheduled) prices$Date[decision_row] else as.Date(NA)

    # NEW: Apply stop loss if enabled
    if (!is.null(stop_loss) && i > 1) {
      # Find date range for monitoring
      if (i == 1) {
        prev_date <- date
      } else {
        prev_date <- prices$Date[i-1]
      }

      # Get daily prices between rebalances
      monitor_dates <- stop_monitoring_prices$Date[
        stop_monitoring_prices$Date > prev_date &
          stop_monitoring_prices$Date <= date
      ]

      # Check each monitoring day
      for (monitor_date in as.list(monitor_dates)) {
        if (!is.null(cash_curve)) credit_interest(monitor_date)
        monitor_idx <- which(stop_monitoring_prices$Date == monitor_date)
        monitor_prices <- unlist(stop_monitoring_prices[monitor_idx, symbol_cols, with = FALSE])

        # Check stops for held positions
        for (s in seq_along(symbol_cols)) {
          symbol <- symbol_cols[s]

          # Skip if no position or already stopped
          if (current_shares[s] <= 0 || position_stopped[s]) next

          # Check if stop triggered
          if (!is.na(entry_prices[s]) && !is.na(monitor_prices[s])) {
            price_change <- (monitor_prices[s] - entry_prices[s]) / entry_prices[s]

            if (price_change <= -stop_loss) {
              # STOP TRIGGERED!
              if (verbose) {
                cat(sprintf("  Stop loss triggered for %s on %s (%.1f%% loss)\n",
                            symbol, monitor_date, price_change * 100))
              }

              # Execute stop loss sale
              shares_to_sell <- current_shares[s]
              trade <- .pt_trade_record(monitor_date,symbol,-shares_to_sell,monitor_prices[s],
                                         commission,slippage,"StopLoss")
              transactions[[length(transactions)+1L]] <- trade
              current_shares[s] <- 0
              current_cash <- current_cash + trade$CashChange
              commissions_by_date[i] <- commissions_by_date[i] + trade$Commission
              slippage_by_date[i] <- slippage_by_date[i] + trade$Slippage
              position_stopped[s] <- TRUE

              # Clear target weight to prevent re-entry this period
              target_weights[s] <- 0
            }
          }
        }
      }
    }

    if (!is.null(cash_curve)) credit_interest(date)
    # Calculate current portfolio value
    position_values <- current_shares * current_prices
    position_values[is.na(position_values)] <- 0
    total_position_value <- sum(position_values)
    current_value <- total_position_value + current_cash

    # Calculate target positions (accounting for stopped positions)
    target_values <- current_value * target_weights
    target_shares <- floor(target_values / current_prices)
    target_shares[is.na(target_shares)] <- 0

    # Calculate trades needed
    trades_needed <- if (scheduled) target_shares - current_shares else rep(0,length(symbol_cols))

    if (scheduled) {
      # Quotes measure the reallocation. The fill ledger separately records costs.
      pre_trade[i] <- current_value
      amount <- .pt_one_way(trades_needed * current_prices)
      requested[i] <- amount / current_value
      if (!is.null(max_turnover) && amount > max_turnover * current_value) {
        limited[i] <- TRUE
        trades_needed <- .pt_limit_rebalance(trades_needed, current_prices, amount,
                                             max_turnover * current_value)
      }
    }

    # Sales precede purchases. Costs enter cash at each fill.
    zero_cost_sale_proceeds <- 0
    for (s in which(trades_needed < 0 & current_shares > 0)) {
      q <- -min(abs(trades_needed[s]),current_shares[s])
      trade <- .pt_trade_record(date,symbol_cols[s],q,current_prices[s],commission,slippage,"Rebalance",decision_date)
      transactions[[length(transactions)+1L]] <- trade
      current_shares[s] <- current_shares[s]+q
      sell_value[i] <- sell_value[i] - q * current_prices[s]
      if (charged) current_cash <- current_cash+trade$CashChange else
        zero_cost_sale_proceeds <- zero_cost_sale_proceeds+trade$CashChange
      commissions_by_date[i] <- commissions_by_date[i]+trade$Commission
      slippage_by_date[i] <- slippage_by_date[i]+trade$Slippage
      if (current_shares[s]==0) { entry_prices[s] <- NA_real_; position_stopped[s] <- FALSE }
    }
    # Retain the original summation order when execution costs are disabled.
    if (!charged) current_cash <- current_cash+zero_cost_sale_proceeds
    for (s in which(trades_needed > 0)) {
      q <- trades_needed[s]
      unit_cost <- current_prices[s]*(1+slippage)*(1+commission)
      if (charged || limited[i]) {
        q <- min(q,max(0,floor((current_cash+1e-10)/unit_cost)))
        if (q<=0) next
      } else if (q*unit_cost > current_cash+0.01) next
      if (is.null(first_fill_equity)) first_fill_equity <- current_value
      trade <- .pt_trade_record(date,symbol_cols[s],q,current_prices[s],commission,slippage,"Rebalance",decision_date)
      transactions[[length(transactions)+1L]] <- trade
      current_shares[s] <- current_shares[s]+q
      buy_value[i] <- buy_value[i] + q * current_prices[s]
      current_cash <- current_cash+trade$CashChange
      commissions_by_date[i] <- commissions_by_date[i]+trade$Commission
      slippage_by_date[i] <- slippage_by_date[i]+trade$Slippage
      entry_prices[s] <- trade$Price
      position_stopped[s] <- FALSE
    }

    # Record state
    data.table::set(positions, i = i, j = symbol_cols, value = as.list(current_shares))
    cash[i] <- current_cash
    portfolio_values[i] <- if (charged) sum(current_shares*current_prices)+current_cash else current_value

    if (verbose && i %% 10 == 0) {
      cat(sprintf("  Processed %d/%d periods (%.1f%%)\r",
                  i, n_periods, 100 * i / n_periods))
    }
  }

  if (verbose) cat("\n")

  # Combine transactions
  if (length(transactions) > 0) {
    transactions_df <- rbindlist(transactions)
  } else {
    transactions_df <- .pt_empty_transactions()
  }

  # Calculate returns
  returns <- c(portfolio_values[1L]/initial_capital-1, diff(portfolio_values) / head(portfolio_values, -1))

  if (nrow(transactions_df)) {
    first_trade_idx <- match(transactions_df$Date[1L], prices$Date)
    if (is.na(first_trade_idx)) first_trade_idx <- which(prices$Date >= transactions_df$Date[1L])[1L]
    warmup_periods <- first_trade_idx - 1L
  } else {
    first_trade_idx <- NA_integer_
    warmup_periods <- n_periods
  }
  # Calculate metrics from first trade
  if (!is.na(first_trade_idx) && warmup_periods > 0 && first_trade_idx <= n_periods) {
    active_start_value <- first_fill_equity
    active_end_value <- tail(portfolio_values, 1)
    active_return <- (active_end_value / active_start_value) - 1
    active_returns <- returns[first_trade_idx:length(returns)]
    active_returns[1L] <- portfolio_values[first_trade_idx] / first_fill_equity - 1
  } else {
    active_return <- (tail(portfolio_values, 1) / initial_capital) - 1
    active_returns <- returns
  }

  saved <- executions[kept]
  reallocated <- data.table::data.table(
    Date=prices$Date[saved], DecisionDate=prices$Date[decisions[kept]],
    PreTradeEquity=pre_trade[saved], Requested=requested[saved],
    BuyValue=buy_value[saved], SellValue=sell_value[saved],
    Turnover=pmax(buy_value[saved],sell_value[saved])/pre_trade[saved],
    Limited=limited[saved])

  # Create result object
  result <- list(
    # Metadata
    name = name,
    initial_capital = initial_capital,
    start_date = min(prices$Date),
    end_date = max(prices$Date),
    n_periods = n_periods,
    symbols = symbol_cols,

    # NEW: Stop loss info
    stop_loss = stop_loss,
    stop_loss_trades = if (!is.null(stop_loss)) {
      sum(transactions_df$Type == "StopLoss", na.rm = TRUE)
    } else 0,

    # Warmup information
    warmup_periods = warmup_periods,
    active_periods = n_periods - warmup_periods,
    first_trade_date = if (is.na(first_trade_idx)) as.Date(NA) else prices$Date[first_trade_idx],

    # Core data
    dates = prices$Date,
    positions = positions,
    cash = cash,
    cash_interest = cash_interest,
    first_fill_equity = first_fill_equity,
    portfolio_values = portfolio_values,
    returns = returns,
    transactions = transactions_df,

    rebalance_turnover = reallocated,
    execution = list(rebalance=rebalance, trade_delay=trade_delay, cash_rate=cash_rate,
                     max_turnover=max_turnover,
                     commission_bps=commission_bps, slippage_bps=slippage_bps,
                     returns_basis=if(charged) "net" else "gross"),
    decision_dates = prices$Date[decisions],
    rebalance_dates = prices$Date[executions[kept]],
    costs = data.table::data.table(Date=prices$Date,Commission=commissions_by_date,
                                   Slippage=slippage_by_date,Total=commissions_by_date+slippage_by_date),
    # Input data
    prices = prices,
    weights = weights,

    # Summary statistics
    final_value = tail(portfolio_values, 1),
    total_return = active_return,
    total_return_with_warmup = (tail(portfolio_values, 1) / initial_capital) - 1,
    n_transactions = nrow(transactions_df),

    # Store for other calculations
    first_trade_idx = first_trade_idx,
    active_returns = if (is.na(first_trade_idx)) numeric() else active_returns
  )

  # Add S3 class for custom methods
  class(result) <- c("backtest_result", "list")

  if (!identical(metrics, FALSE)) {
    result$metric_options <- if (is.list(metrics)) metrics else list()
    result$metrics <- backtest_metrics(result)
  }
  return(result)
}



###############################################################################
# VALIDATION FUNCTIONS
###############################################################################

validate_backtest_inputs <- function(prices, weights, initial_capital, return_panels = FALSE) {
  if (!is.data.frame(prices) || !is.data.frame(weights)) stop("prices and weights must be data frames.")
  if (!all(c("Date") %in% names(prices)) || !"Date" %in% names(weights)) stop("Date column required.")
  if (!identical(dim(prices), dim(weights)) || !identical(names(prices), names(weights))) stop("prices and weights must have the same dimensions and column names.")
  if (nrow(prices) < 1L || ncol(prices) < 2L) stop("At least one date and asset required.")
  if (anyDuplicated(names(prices))) stop("Duplicate column names.")
  .pt_check_dates(prices$Date, "prices"); .pt_check_dates(weights$Date, "weights")
  if (!.pt_same_dates(prices$Date, weights$Date)) stop("prices and weights must have the same dates.")
  if (!is.numeric(initial_capital) || length(initial_capital) != 1L || !is.finite(initial_capital) || initial_capital <= 0) stop("initial_capital must be positive and finite.")
  syms <- setdiff(names(prices), "Date")
  P <- as.matrix(as.data.frame(prices)[syms]); W <- as.matrix(as.data.frame(weights)[syms])
  if (!is.numeric(P) || any(!is.finite(P) | P <= 0)) stop("Prices must be finite and positive; missing-price valuation is not supported.")
  if (!is.numeric(W) || any(!is.finite(W) | W < 0) || any(rowSums(W) > 1 + 1e-10)) stop("Weights must be finite, non-negative and sum to at most one.")
  # Reuse the validated rows for execution. The public tables stay separate.
  if (return_panels) return(list(prices = P, weights = W))
  TRUE
}

###############################################################################
# S3 METHODS FOR BACKTEST RESULTS
###############################################################################

#' Print Backtest Results
#'
#' @description
#' S3 print method for backtest results. Shows key performance metrics.
#'
#' @param x backtest_result object
#' @param ... Additional arguments (unused)
#' @param periods_per_year Optional positive sampling rate for volatility scaling.
#'   NULL uses the number of active return intervals divided by elapsed years.
#'   This reporting choice does not change trades or rebalancing.
#' @details
#' Uses [backtest_metrics()] conventions. With metrics enabled the expanded
#' report is printed alongside the usual compact portfolio summary.
#' Annualised Sharpe uses arithmetic excess returns. CAGR remains separate.
#'
#' @return Invisible copy of x
#' @export
#' @examples
#' data("sample_prices_weekly")
#' mom <- calc_momentum(sample_prices_weekly, lookback = 12)
#' sel <- filter_top_n(mom, n = 10)
#' W   <- weight_equally(sel)
#' res <- run_backtest(sample_prices_weekly, W)
#' print(res)
print.backtest_result <- function(x, ..., periods_per_year = NULL) {
  expanded <- !is.null(x[["metrics"]])
  reporting <- if (expanded) backtest_metrics(x, periods_per_year) else
    .pt_reporting_stats(x, periods_per_year)
  cat("Backtest Result: ", x$name, "\n")
  cat("=====================================\n")
  if (!is.null(x$execution) && x$execution$returns_basis=="net")
    cat(sprintf("Net of execution costs: commission %.3f bps; adverse slippage %.3f bps.\n",
                x$execution$commission_bps,x$execution$slippage_bps))

  # Show warmup information if present
  if (is.na(x$first_trade_idx)) {
    cat("No trades executed; cash held throughout.\n")
  } else if (x$warmup_periods > 0) {
    cat(sprintf("Warmup Period: %d observations (no trading)\n", x$warmup_periods))
    cat(sprintf("Active Period: %s to %s (%d observations)\n",
                x$first_trade_date, x$end_date, x$active_periods))
  } else {
    cat(sprintf("Period: %s to %s (%d observations)\n",
                x$start_date, x$end_date, x$n_periods))
  }

  cat(sprintf("Initial Capital: $%s\n", format(x$initial_capital, big.mark = ",")))
  cat(sprintf("Final Value: $%s\n", format(round(x$final_value), big.mark = ",")))

  # Show both returns if there's warmup
  if (x$warmup_periods > 0 && !is.na(x$first_trade_idx)) {
    cat(sprintf("Total Return (active period): %.2f%%\n", x$total_return * 100))
    cat(sprintf("Total Return (full period): %.2f%%\n", x$total_return_with_warmup * 100))
  } else {
    cat(sprintf("Total Return: %.2f%%\n", x$total_return * 100))
  }

  cat(sprintf("Transactions: %d\n", x$n_transactions))
  if (!is.null(x$execution$max_turnover)) {
    cat(sprintf("Scheduled reallocation limit: %.2f%% (scaled %d of %d rebalances)\n",
                100*x$execution$max_turnover,sum(x$rebalance_turnover$Limited),
                nrow(x$rebalance_turnover)))
  }

  a <- reporting$annualisation
  cat(sprintf("\nAnnualisation window: %s to %s (%.6f elapsed years; days/365.25)\n",
              a$start, a$end, a$years))
  cat(sprintf("Volatility scaling: %.6f intervals/year (%s)%s\n",
              a$periods_per_year, a$frequency_source,
              if (a$unequal_intervals) "; unequal intervals: approximation" else ""))
  cat(sprintf("Annualized Return: %.2f%%\n", reporting$annualized_return * 100))
  cat(sprintf("Annualized Volatility: %.2f%%\n", reporting$volatility * 100))
  cat(sprintf("Sharpe Ratio (arithmetic excess): %.2f\n", reporting$sharpe_ratio))

  cat(sprintf("Max Drawdown: %.2f%%\n", reporting$max_drawdown * 100))
  if (any(x$cash_interest != 0)) cat(sprintf("Interest earned on cash (full period): %.2f\n", sum(x$cash_interest)))
  if (expanded) {
    cat("Extended metrics (fractions for returns, account currency for amounts)\n")
    print(unlist(reporting[setdiff(names(reporting), "annualisation")]))
  }

  invisible(x)
}

#' Summary method for backtest results
#'
#' @param object A backtest_result object
#' @param ... Additional arguments (unused)
#' @details
#' Annual purchase turnover equals total purchase notional divided by the
#' arithmetic mean of all saved portfolio values and by elapsed years (calendar
#' days/365.25) between the first and last valuation. It includes initial purchases
#' and both endpoint dates' trades; the full window includes warmup. It is not
#' half total traded notional or the target-weight turnover used by
#' [pt_collect_results()]. A single valuation gives NA annual turnover.
#' Return distribution uses the same elapsed intervals as [backtest_metrics()].
#' Purchase turnover and position counts describe the full ledger.
#'
#' @return Invisible copy of the object
#' @export
summary.backtest_result <- function(object, ...) {
  # Detailed summary of backtest results

  x <- object
  reporting <- .pt_reporting_stats(x)
  cat("\nDetailed Summary: ", x$name, "\n")
  cat("=====================================\n")

  # Position summary
  positions_held <- rowSums(x$positions[, -"Date"] > 0)
  cat("\nPosition Statistics:\n")
  cat(sprintf("  Average positions held: %.1f\n", mean(positions_held)))
  cat(sprintf("  Max positions held: %d\n", max(positions_held)))
  cat(sprintf("  Periods fully invested: %d (%.1f%%)\n",
              sum(x$cash < x$initial_capital * 0.01),
              100 * sum(x$cash < x$initial_capital * 0.01) / x$n_periods))

  # Transaction summary
  if (nrow(x$transactions) > 0) {
    cat("\nTransaction Summary:\n")
    cat(sprintf("  Total trades: %d\n", nrow(x$transactions)))
    cat(sprintf("  Avg trades per period: %.1f\n",
                nrow(x$transactions) / x$n_periods))

    cat(sprintf("  Annual purchase turnover (full period): %.1f%%\n", reporting$annual_purchase_turnover * 100))
    cat(sprintf("  Turnover window: %s to %s (%.6f elapsed years; days/365.25)\n",
                reporting$annualisation$full_start, reporting$annualisation$full_end,
                reporting$annualisation$full_years))
    cat("  Includes initial purchases; denominator is mean full-period equity.\n")
  }

  r <- reporting$window$r
  if (!length(r)) {
    cat("No elapsed return intervals.\n")
    return(invisible(x))
  }
  cat("\nReturn Distribution:\n")
  cat(sprintf("  Mean return: %.3f%%\n", mean(r) * 100))
  cat(sprintf("  Median return: %.3f%%\n", median(r) * 100))
  cat(sprintf("  Best period: %.2f%%\n", max(r) * 100))
  cat(sprintf("  Worst period: %.2f%%\n", min(r) * 100))
  cat(sprintf("  Positive periods: %d (%.1f%%)\n",
              sum(r > 0),
              100 * sum(r > 0) / length(r)))

  invisible(x)
}



#' Plot Backtest Results
#'
#' @description
#' S3 plot method for visualizing backtest performance.
#'
#' @param x backtest_result object
#' @param type Use "performance" for portfolio value and drawdown,
#'   "positions" for the number of holdings or "weights" for target
#'   weights. Actual holdings can differ between executions.
#' @param ... Additional plotting parameters
#'
#' @return NULL (creates plot)
#' @export
#' @examples
#' data("sample_prices_weekly")
#' mom <- calc_momentum(sample_prices_weekly, lookback = 12)
#' sel <- filter_top_n(mom, n = 10)
#' W   <- weight_equally(sel)
#' res <- run_backtest(sample_prices_weekly, W)
#' if (interactive()) plot(res, type = "performance")
plot.backtest_result <- function(x, type = "performance", ...) {
  # Save and restore only mfrow
  old_mfrow <- par("mfrow")
  on.exit(par(mfrow = old_mfrow))

  # Plot backtest results
  if (type == "performance") {
    # Equity curve
    par(mfrow = c(2, 1))

    # Portfolio value
    plot(x$dates, x$portfolio_values, type = "l",
         main = paste(x$name, "- Portfolio Value"),
         xlab = "Date", ylab = "Portfolio Value ($)",
         col = "darkblue", lwd = 2)
    grid()

    # Drawdown
    dd <- .pt_result_drawdowns(x)
    plot(x$dates, dd * 100, type = "l",
         main = "Drawdown %",
         xlab = "Date", ylab = "Drawdown (%)",
         col = "darkred", lwd = 2)
    grid()
    abline(h = 0, lty = 2)

  } else if (type == "positions") {
    # Position counts over time
    positions_held <- rowSums(x$positions[, -"Date"] > 0)
    plot(x$dates, positions_held, type = "l",
         main = paste(x$name, "- Number of Positions"),
         xlab = "Date", ylab = "Number of Holdings",
         col = "darkgreen", lwd = 2)
    grid()

  } else if (type == "weights") {
    # Weight distribution over time
    symbol_cols <- setdiff(names(x$weights), "Date")
    # Get top 5 by average weight
    avg_weights <- colMeans(x$weights[, symbol_cols, with = FALSE], na.rm = TRUE)
    top_symbols <- names(sort(avg_weights, decreasing = TRUE))[1:min(5, length(avg_weights))]
    # Plot weights
    plot(x$dates, rep(0, length(x$dates)), type = "n",
         ylim = c(0, 1),
         main = paste(x$name, "- Target Portfolio Weights"),
         xlab = "Date", ylab = "Weight")
    colors <- c("red", "blue", "green", "orange", "purple")
    for (i in seq_along(top_symbols)) {
      lines(x$dates, x$weights[[top_symbols[i]]],
            col = colors[i], lwd = 2)
    }
    legend("topright", legend = top_symbols,
           col = colors[1:length(top_symbols)], lwd = 2)
    grid()
  }
}

###############################################################################
# UTILITY FUNCTIONS
###############################################################################

#' Calculate Portfolio Drawdowns
#'
#' @description
#' Calculates drawdown series from portfolio values. Drawdown is the
#' percentage decline from the previous peak.
#'
#' @param values Numeric vector of portfolio values
#'
#' @return Numeric vector of drawdown percentages (negative values)
#' @keywords internal
calculate_drawdowns <- function(values) {
  # FIXED: Handle zero/NA in cummax
  cummax_values <- cummax(values)

  # Avoid division by zero
  drawdowns <- safe_divide(values - cummax_values, cummax_values)

  # If cummax is 0 (shouldn't happen with positive portfolio values), set to 0
  drawdowns[cummax_values == 0] <- 0

  return(drawdowns)
}


#' Calculate Annualized Return
#'
#' @description
#' Converts total return to annualized return based on time period.
#'
#' @param result Backtest result object
#'
#' @return Annualized return as decimal (0.1 = 10%)
#' @keywords internal
calculate_annualized_return <- function(result) {
  # Calculate annualized return
  years <- as.numeric(result$end_date - result$start_date) / 365.25
  annualized <- (result$final_value / result$initial_capital)^(1/years) - 1
  return(annualized)
}
