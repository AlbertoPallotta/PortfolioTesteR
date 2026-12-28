#' Download current S&P 500 stock sectors
#'
#' Reads the current constituents table on Wikipedia using the optional
#' package rvest. With no arguments the whole table is returned.
#' @param symbols Optional character vector of ticker symbols. Requests are
#'   matched in order, ignoring case and converting dots to Yahoo-style dashes.
#'   Duplicate requests are returned once using Yahoo-style symbols.
#' @param prices Optional price table returned by [yahoo_adapter()] or
#'   [load_market_prices()]. Supply prices or symbols. With prices the
#'   output matches the actual asset column names and order. Omit both
#'   arguments to request the full current table.
#' @param save_to Optional path to a new CSV file. By default nothing is saved.
#' @return A data.table with Symbol, Security, Sector, SubIndustry, Industry,
#'   RetrievedOn (UTC date of download) and Source (page URL). Industry is
#'   a simplified sub-industry label retained for compatibility.
#' @details A missing match or sector stops the call before saving a CSV.
#'   Yahoo covers assets outside the current S&P 500. For those securities,
#'   supply your own verified Symbol and Sector table instead. This function
#'   does not infer a sector or silently remove holdings.
#'   The date records when the page was retrieved. The page can change
#'   and may lag index changes. Its latest members and classifications cannot
#'   reconstruct a historical universe. Applying them to earlier periods can
#'   introduce survivorship and look-ahead bias. Use dated, point-in-time data
#'   for historical research. Respect source terms for access, saving and reuse.
#' @seealso [yahoo_adapter()], [simulate_example_market()], [rank_within_sector()]
#' @export
#' @examples
#' # Offline example with fictional stocks
#' market <- simulate_example_market()
#' head(market$sectors)
#' \dontrun{
#' # Optional internet access
#' prices <- yahoo_adapter(c("AAPL", "MSFT"), "2024-01-01", "2025-01-01")
#' sectors <- download_sp500_sectors(prices = prices)
#' all_sectors <- download_sp500_sectors(save_to = "current_sectors.csv")
#' }
download_sp500_sectors <- function(symbols = NULL, save_to = NULL, prices = NULL) {
  normalise <- function(x) gsub(".", "-", toupper(trimws(x)), fixed = TRUE)
  if (!is.null(prices)) {
    if (!is.null(symbols)) stop("Supply either prices or symbols.")
    if (!is.data.frame(prices) || !nrow(prices) || ncol(prices) < 2L ||
        names(prices)[1L] != "Date") stop("Supply a price table with Date first.")
    original <- .pt_market_symbols(names(prices)[-1L])
    if (anyDuplicated(normalise(original)))
      stop("Multiple price columns identify the same ticker after normalisation.")
    symbols <- original
  }
  if (!is.null(symbols)) {
    if (!is.character(symbols) || !length(symbols) || anyNA(symbols) ||
        any(!nzchar(trimws(symbols))))
      stop("Supply non-empty ticker symbols or NULL for all current members.")
    symbols <- unique(normalise(symbols))
  }
  if (!is.null(save_to)) {
    if (!is.character(save_to) || length(save_to) != 1L || is.na(save_to) ||
        !grepl("\\.csv$", save_to, ignore.case = TRUE) || !dir.exists(dirname(save_to)))
      stop("save_to must be a CSV file path in an existing directory.")
    if (file.exists(save_to)) stop("File already exists. Choose a new CSV path.")
  }

  url <- "https://en.wikipedia.org/wiki/List_of_S%26P_500_companies"
  raw <- .pt_constituents(url)
  required <- c("Symbol", "Security", "GICS Sector", "GICS Sub-Industry")
  if (!all(required %in% names(raw)) || !nrow(raw))
    stop("Cannot identify the current constituents table. Check the source page.")
  mapping <- data.table::data.table(
    Symbol = normalise(raw[["Symbol"]]),
    Security = raw[["Security"]],
    Sector = raw[["GICS Sector"]],
    SubIndustry = raw[["GICS Sub-Industry"]],
    Industry = gsub(" \\(.*\\)", "", raw[["GICS Sub-Industry"]]),
    RetrievedOn = as.Date(Sys.time(), tz = "UTC"),
    Source = url
  )
  if (anyDuplicated(mapping$Symbol) || anyNA(mapping$Symbol) || any(!nzchar(mapping$Symbol)))
    stop("The current table contains duplicate or missing symbols.")
  if (!is.null(symbols)) {
    rows <- match(symbols, mapping$Symbol)
    missing <- is.na(rows) | is.na(mapping$Sector[rows]) | !nzchar(trimws(mapping$Sector[rows]))
    if (any(missing)) {
      requested <- if (is.null(prices)) symbols else original
      stop("No current S&P 500 sector for: ", paste(requested[missing], collapse = ", "),
           ". Supply a verified Symbol and Sector table for this universe.", call. = FALSE)
    }
    mapping <- mapping[rows, ]
    if (!is.null(prices)) data.table::set(mapping, j = "Symbol", value = original)
  } else {
    missing <- is.na(mapping$Sector) | !nzchar(trimws(mapping$Sector))
    if (any(missing)) stop("Missing current sectors for: ", paste(mapping$Symbol[missing], collapse = ", "))
  }
  if (!is.null(save_to)) data.table::fwrite(mapping, file = save_to)
  mapping
}

.pt_constituents <- function(url) {
  if (!requireNamespace("rvest", quietly = TRUE))
    stop("Install the optional package 'rvest' to download current sectors.")
  tryCatch({
    page <- rvest::read_html(url)
    node <- rvest::html_node(page, "#constituents")
    rvest::html_table(node)
  }, error = function(e) stop("Cannot read current sector mappings. ",
                              conditionMessage(e), call. = FALSE))
}

#' Update VIX data in database
#'
#' @param db_path Path to SQLite database
#' @param from_date Start date for update (NULL = auto-detect)
#' @return Number of rows updated (invisible)
#' @export
#' @examples
#' # RSQLite creates a temporary database. The example runs offline.
#' if (requireNamespace("RSQLite", quietly = TRUE)) {
#'   db_path <- tempfile(fileext = ".sqlite")
#'   db <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)
#'   RSQLite::dbExecute(db, paste(
#'     "CREATE TABLE stocks (date TEXT, symbol TEXT, price REAL,",
#'     "price_adjusted REAL, PRIMARY KEY (date, symbol))"
#'   ))
#'   print(RSQLite::dbListFields(db, "stocks"))
#'   RSQLite::dbDisconnect(db)
#'
#'   # Set to TRUE only if authorised to download from Yahoo Finance.
#'   # This requires quantmod and writes VIX prices to the temporary file.
#'   download <- FALSE
#'   if (download) {
#'     rows <- update_vix_in_db(db_path, from_date = Sys.Date() - 7)
#'     print(rows)
#'   }
#'   unlink(db_path)
#' }
update_vix_in_db <- function(db_path, from_date = NULL) {
  # Check requirements
  if (!requireNamespace("RSQLite", quietly = TRUE)) {
    stop("RSQLite required. Install with: install.packages('RSQLite')")
  }
  if (!requireNamespace("quantmod", quietly = TRUE)) {
    stop("quantmod required. Install with: install.packages('quantmod')")
  }

  # Connect to database
  db <- RSQLite::dbConnect(RSQLite::SQLite(), db_path)  # CHANGED
  on.exit(RSQLite::dbDisconnect(db))  # CHANGED

  # Get last VIX date if from_date not specified
  if (is.null(from_date)) {
    last_date <- RSQLite::dbGetQuery(db, "SELECT MAX(date) as last_date FROM stocks WHERE symbol = 'VIX'")$last_date  # CHANGED
    from_date <- if(is.na(last_date)) "2014-01-01" else as.Date(last_date) + 1
  }

  cat(sprintf("Updating VIX from %s\n", from_date))

  # Download VIX (using ^VIX)
  tryCatch({
    vix_data <- quantmod::getSymbols("^VIX",  # CHANGED
                                     src = 'yahoo',
                                     from = from_date,
                                     to = Sys.Date(),
                                     auto.assign = FALSE,
                                     warnings = FALSE)

    if (nrow(vix_data) == 0) {
      cat("No new data to update\n")
      return(invisible(0))
    }

    # Convert to database format
    vix_df <- data.table::data.table(  # CHANGED
      date = format(index(vix_data), "%Y-%m-%d"),
      symbol = "VIX",
      price = as.numeric(quantmod::Cl(vix_data)),  # CHANGED
      price_adjusted = as.numeric(quantmod::Ad(vix_data))  # CHANGED
    )

    # Insert into database
    for (i in 1:nrow(vix_df)) {
      RSQLite::dbExecute(db,  # CHANGED
                         "INSERT OR REPLACE INTO stocks (date, symbol, price, price_adjusted) VALUES (?, ?, ?, ?)",
                         params = list(vix_df$date[i], vix_df$symbol[i], vix_df$price[i], vix_df$price_adjusted[i])
      )
    }

    cat(sprintf("Updated %d days of VIX data\n", nrow(vix_df)))
    return(invisible(nrow(vix_df)))

  }, error = function(e) {
    cat("Error updating VIX:", e$message, "\n")
    return(invisible(-1))
  })
}
