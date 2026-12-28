test_that("a single seed supplies consistent calendars, sectors and benchmark", {
  set.seed(13)
  expected <- .Random.seed
  m <- simulate_example_market()
  expect_identical(.Random.seed, expected)
  expect_equal(m, simulate_example_market(42))
  expect_false(identical(m$daily$SIM01, simulate_example_market(43)$daily$SIM01))
  expect_error(simulate_example_market(2.5), "integer")
  expect_identical(names(m), c("daily", "weekly", "monthly", "sectors", "benchmark"))
  expect_equal(unname(vapply(m, nrow, integer(1))), c(1305, 261, 60, 20, 1305))
  expect_identical(names(m$daily)[-1], m$sectors$Symbol)
  expect_equal(as.integer(table(m$sectors$Sector)), rep(5, 4))
  expect_true(all(as.matrix(m$daily[, -1]) > 0))
  expect_true(all(format(m$weekly$Date, "%u") == "5"))
  expect_equal(m$weekly, m$daily[match(m$weekly$Date, m$daily$Date), ])
  last <- !duplicated(format(m$daily$Date, "%Y-%m"), fromLast = TRUE)
  expect_equal(m$monthly, m$daily[last, ])
  expect_identical(m$benchmark$Date, m$daily$Date)
  expect_equal(m$benchmark$SimIndex, rowMeans(as.matrix(m$daily[, -1])))
  expect_equal(m$benchmark$SimIndex[1], 100)
  e <- new.env(parent = emptyenv())
  samples <- c(daily = "sample_prices_daily", weekly = "sample_prices_weekly",
               monthly = "sample_prices_monthly", sectors = "sample_stock_sectors",
               benchmark = "sample_benchmark")
  for (nm in names(samples)) {
    utils::data(list = samples[[nm]], package = "PortfolioTesteR", envir = e)
    expect_equal(m[[nm]], e[[samples[[nm]]]])
  }
  ranks <- rank_within_sector(calc_momentum(m$weekly, 12), m$sectors)
  expect_identical(names(ranks), names(m$weekly))
  expect_false(anyNA(tail(ranks, 1)))
})

test_that("current sector snapshots match symbols in order and preserve the source", {
  fake_page <- function(url) {
    data.frame(Symbol = c("SIM.A", "SIMB", "SIMC"), Security = c("A", "B", "C"),
               "GICS Sector" = c("Sector1", "Sector1", "Sector2"),
               "GICS Sub-Industry" = c("X (A)", "X", "Y"), check.names = FALSE)
  }
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp))
  local_mocked_bindings(.pt_constituents = fake_page, .package = "PortfolioTesteR")
  expect_equal(nrow(download_sp500_sectors()), 3)
  expect_error(download_sp500_sectors(c("simc", " SIM.A ", "SIM-A", "OTHER"),
                                      save_to = tmp), "OTHER")
  expect_false(file.exists(tmp))
  s <- download_sp500_sectors(c("simc", " SIM.A ", "SIM-A"), save_to = tmp)
  expect_identical(s$Symbol, c("SIMC", "SIM-A"))
  expect_identical(s$Industry, c("Y", "X"))
  expect_s3_class(s$RetrievedOn, "Date")
  expect_true(all(s$RetrievedOn == as.Date(Sys.time(), tz = "UTC")))
  expect_true(all(grepl("en.wikipedia.org/wiki/", s$Source, fixed = TRUE)))
  saved <- utils::read.csv(tmp)
  expect_identical(saved$Symbol, s$Symbol)
  expect_identical(saved$RetrievedOn, as.character(s$RetrievedOn))
  expect_identical(saved$Source, s$Source)
  expect_error(download_sp500_sectors(save_to = tmp), "already exists")
  expect_error(download_sp500_sectors(save_to = "test.txt"), "CSV")
  expect_error(download_sp500_sectors("OTHER"), "OTHER")
  expect_error(download_sp500_sectors(c(" ", NA)), "ticker")
})

test_that("a changed sector table fails clearly", {
  local_mocked_bindings(.pt_constituents = function(url) data.frame(Symbol = "SIM"),
                        .package = "PortfolioTesteR")
  expect_error(download_sp500_sectors(), "constituents table")
})

test_that("Yahoo requests use Close and preserve symbol order without live requests", {
  skip_if_not_installed("quantmod")
  skip_if_not_installed("xts")
  fake_get <- function(Symbols, src, from, to, auto.assign, ...) {
    stopifnot(src == "yahoo", !auto.assign, from == "2025-01-29", to == "2025-02-03",
              Symbols %in% c("SIM01", "SIM02"))
    close <- (if (Symbols == "SIM01") 20 else 100) + 1:5
    bars <- cbind(Open = close - 1, High = close + 1, Low = close - 2,
                  Close = close, Adjusted = close * 0.5)
    xts::xts(bars, order.by = as.Date("2025-01-29") + 0:4)
  }
  local_mocked_bindings(.pt_yahoo_request = fake_get, .package = "PortfolioTesteR")
  daily <- yahoo_adapter(c("SIM02", "SIM01"), "2025-01-29", "2025-02-03")
  expect_identical(names(daily), c("Date", "SIM02", "SIM01"))
  expect_equal(daily$SIM01, 21:25)
  expect_equal(daily$SIM02, 101:105)
  monthly <- yahoo_adapter(c("SIM02", "SIM01"), "2025-01-29", "2025-02-03", "monthly")
  expect_equal(monthly$SIM01, c(23, 25))
  expect_equal(monthly$SIM02, c(103, 105))
})
