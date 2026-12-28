.pt_trade_record <- function(date,symbol,shares,quote,commission,slippage,type,decision_date=as.Date(NA)) {
  fill <- quote * (1+sign(shares)*slippage)
  value <- shares*fill
  fee <- abs(value)*commission
  slip <- abs(shares)*quote*slippage
  data.table::data.table(Date=date,Symbol=symbol,Shares=shares,Price=fill,
                         Value=value,Type=type,QuotePrice=quote,Commission=fee,
                         Slippage=slip,CashChange=-value-fee,DecisionDate=decision_date)
}

.pt_empty_transactions <- function() {
  data.table::data.table(Date=as.Date(character()),Symbol=character(),Shares=numeric(),
                         Price=numeric(),Value=numeric(),Type=character(),QuotePrice=numeric(),
                         Commission=numeric(),Slippage=numeric(),CashChange=numeric(),
                         DecisionDate=as.Date(character()))
}

.pt_result_drawdowns <- function(result) {
  # Include pre-trade starting capital; the first execution cost is a real loss.
  calculate_drawdowns(c(result$initial_capital,result$portfolio_values))[-1L]
}
