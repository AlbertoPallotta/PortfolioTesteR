#' Create, extend and read a local SQLite price database
#'
#' Save daily prices you already have permission to store. These three
#' functions work offline. To obtain prices separately see [yahoo_adapter()].
#' @param db_path Path to a local SQLite file. Creation requires a new file.
#'   Updating and reading require an existing file.
#' @param prices Daily price table with unique increasing Date values followed
#'   by numeric asset columns. Missing prices are omitted. Use consistent
#'   price definitions and currencies when extending the same series.
#' @param symbols Optional character vector, in the order you want back.
#'   By default load every locally stored symbol.
#' @param start_date,end_date Optional inclusive dates in YYYY-MM-DD format.
#' @param frequency One of "daily", "weekly", "monthly".
#' @details The optional RSQLite package is required. Each date and symbol
#'   identifies one observation in the stocks table. Updates add missing
#'   observations and keep existing prices on overlaps. Store a revised
#'   history in a new file. These functions do not infer adjusted prices or
#'   store sector classifications. The separate [sql_adapter()] can request
#'   data online with auto_update = TRUE.
#' @return Creation and update return the path invisibly. Loading returns
#'   a wide data.table with a Date column followed by the symbols.
#' @examplesIf requireNamespace("RSQLite", quietly = TRUE)
#' data(sample_prices_daily)
#' prices <- as.data.frame(sample_prices_daily)[1:10, 1:4]
#' db <- tempfile(fileext = ".sqlite")
#' create_market_database(db, prices[1:6, ])
#' update_market_database(db, prices[7:10, ])
#' saved_prices <- load_market_prices(db, symbols = c("SIM01", "SIM03"))
#' tail(saved_prices)
#' unlink(db)
#' @export
create_market_database <- function(db_path, prices) {
  .pt_store_market(db_path, prices, create = TRUE)
}

#' @rdname create_market_database
#' @export
update_market_database <- function(db_path, prices) {
  .pt_store_market(db_path, prices, create = FALSE)
}

#' @rdname create_market_database
#' @export
load_market_prices <- function(db_path, symbols = NULL, start_date = NULL,
                               end_date = NULL, frequency = "daily") {
  .pt_sqlite()
  if (!file.exists(db_path)) stop("Market database does not exist: ", db_path)
  db <- RSQLite::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
  on.exit(RSQLite::dbDisconnect(db))
  if (is.null(symbols)) {
    symbols <- RSQLite::dbGetQuery(db, "SELECT DISTINCT symbol FROM stocks ORDER BY symbol")$symbol
  }
  .pt_read_market(db, .pt_market_symbols(symbols), .pt_market_dates(start_date, end_date), frequency)
}

.pt_sqlite <- function() {
  if (!requireNamespace("RSQLite", quietly = TRUE))
    stop("Install the optional RSQLite package to use a local market database.")
}

.pt_market_symbols <- function(symbols) {
  if (!is.character(symbols) || !length(symbols) || anyNA(symbols) ||
      any(!nzchar(trimws(symbols))) || anyDuplicated(symbols) || "Date" %in% symbols)
    stop("Use distinct non-empty stock symbols and reserve Date for the calendar.")
  symbols
}

.pt_market_dates <- function(start_date, end_date) {
  one <- function(x) {
    if (is.null(x)) return(NULL)
    if (length(x) != 1L || is.na(x) || !(inherits(x, "Date") || is.character(x)) ||
        !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", as.character(x)) ||
        is.na(as.Date(x, format = "%Y-%m-%d"))) stop("Use a valid YYYY-MM-DD date.")
    as.Date(x)
  }
  lo <- one(start_date)
  hi <- one(end_date)
  if (!is.null(lo) && !is.null(hi) && lo > hi) stop("start_date must not exceed end_date.")
  list(start = lo, end = hi)
}

.pt_read_market <- function(db, symbols, dates, frequency) {
  frequency <- match.arg(frequency, c("daily", "weekly", "monthly"))
  sql <- paste0("SELECT date, symbol, price FROM stocks WHERE symbol IN (",
                paste(rep("?", length(symbols)), collapse = ","), ")")
  params <- as.list(unname(symbols))
  if (!is.null(dates$start)) {
    sql <- paste(sql, "AND date >= ?")
    params <- c(params, list(as.character(dates$start)))
  }
  if (!is.null(dates$end)) {
    sql <- paste(sql, "AND date <= ?")
    params <- c(params, list(as.character(dates$end)))
  }
  data <- RSQLite::dbGetQuery(db, paste(sql, "ORDER BY date, symbol"), params = params)
  if (!nrow(data)) stop("No data found for specified symbols and date range")
  prices <- standardize_data_format(data, symbol_order = symbols)
  switch(frequency, daily = prices, weekly = convert_to_nweeks(prices, n = 1),
         monthly = convert_to_monthly(prices))
}

.pt_store_market <- function(db_path, prices, create) {
  .pt_sqlite()
  if (create && file.exists(db_path)) stop("File already exists. Choose a new database path.")
  if (!create && !file.exists(db_path)) stop("Market database does not exist: ", db_path)
  if (!is.data.frame(prices) || ncol(prices) < 2L || !nrow(prices) || names(prices)[1L] != "Date")
    stop("Supply daily prices with Date first and one column per stock.")
  .pt_check_dates(prices$Date, "Daily prices")
  symbols <- .pt_market_symbols(names(prices)[-1L])
  for (sym in symbols) {
    x <- prices[[sym]]
    if (!is.numeric(x) || !any(is.finite(x)) || any(is.infinite(x)) || any(x <= 0, na.rm = TRUE))
      stop("Expected positive daily prices for ", sym, ".")
  }
  db <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(RSQLite::dbDisconnect(db))
  RSQLite::dbWithTransaction(db, {
    if (create) init_sql_db(db)
    for (sym in symbols) .pt_append_prices(db, sym, prices$Date, prices[[sym]])
  })
  invisible(db_path)
}

.pt_append_prices <- function(db, sym, dates, close) {
  valid <- is.finite(close) & !is.na(dates)
  if (!any(valid)) return(invisible(0L))
  RSQLite::dbExecute(db,
    "INSERT OR IGNORE INTO stocks (date, symbol, price) VALUES (?, ?, ?)",
    params = list(as.character(dates[valid]), rep(sym, sum(valid)), as.numeric(close[valid])))
}

# Request only the missing edges of each symbol's local history. The caller
# can insert interior gaps from a price table with update_market_database().
update_symbols_in_db <- function(db, symbols, dates) {
  if (!requireNamespace("quantmod", quietly = TRUE)) {
    warning("Install quantmod to update prices. Reading local data only.")
    return(invisible(NULL))
  }
  fetch <- function(sym, start, end) {
    if (start > end) return(invisible(NULL))
    tryCatch({
      stock <- .pt_yahoo_request(sym, src = "yahoo", from = as.character(start),
        to = as.character(end + 1L), auto.assign = FALSE, warnings = FALSE)
      if (is.null(stock) || !NROW(stock)) stop("No prices returned.")
      d <- as.Date(index(stock))
      keep <- !is.na(d) & d >= start & d <= end
      close <- as.numeric(quantmod::Cl(stock))
      if (!any(keep & is.finite(close))) stop("No closes in the requested range.")
      .pt_append_prices(db, sym, d[keep], close[keep])
    }, error = function(e) warning("Failed to update ", sym, " from ", start,
                                  " through ", end, ": ", conditionMessage(e), call. = FALSE))
  }
  end <- if (is.null(dates$end)) Sys.Date() else min(Sys.Date(), dates$end)
  for (sym in symbols) {
    bounds <- RSQLite::dbGetQuery(db,
      "SELECT MIN(date) AS earliest, MAX(date) AS latest FROM stocks WHERE symbol = ?",
      params = list(sym))
    if (is.na(bounds$earliest)) {
      start <- if (is.null(dates$start)) as.Date("2014-01-01") else dates$start
      fetch(sym, start, end)
    } else {
      first <- as.Date(bounds$earliest)
      last <- as.Date(bounds$latest)
      if (!is.null(dates$start) && dates$start < first)
        fetch(sym, dates$start, min(first - 1L, end))
      start <- if (is.null(dates$start)) last + 1L else max(dates$start, last + 1L)
      fetch(sym, start, end)
    }
  }
  invisible(NULL)
}
