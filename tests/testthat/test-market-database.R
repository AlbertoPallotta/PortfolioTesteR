test_that("a local database preserves overlaps, dates, ordering and gaps offline", {
  skip_if_not_installed("RSQLite")
  db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(db))
  d <- as.Date("2024-01-29") + 0:4
  prices <- data.frame(Date = d, A = 10:14, B = c(5, NA, 7:9))
  expect_error(load_market_prices(db), "does not exist")
  expect_false(file.exists(db))
  expect_error(update_market_database(db, prices), "does not exist")
  expect_equal(create_market_database(db, prices[1:3, ]), db)
  expect_error(create_market_database(db, prices), "already exists")
  more <- prices[2:5, ]
  more$A[1] <- 99
  more$B[1] <- 6
  update_market_database(db, more)
  again <- load_market_prices(db, c("B","A"), d[2], d[4])
  expect_named(again, c("Date","B","A"))
  expect_equal(again$Date, d[2:4])
  expect_equal(again$A, 11:13)
  expect_equal(again$B, 6:8)
  expect_equal(load_market_prices(db, frequency="monthly")$A, c(12,14))
  expect_equal(sql_adapter(db, "A", auto_update = FALSE)$A, 10:14)
  expect_error(update_market_database(db, prices[5:1, ]), "unique")
  expect_error(sql_adapter(db, "A", d[4], d[1]), "start_date")
})

test_that("SQLite requests stay inside inclusive bounds, even during backfill", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("quantmod")
  skip_if_not_installed("xts")
  db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(db))
  requests <- character()
  fake_get <- function(Symbols, src, from, to, auto.assign, ...) {
    requests <<- c(requests, paste(Symbols, from, to))
    d <- seq(as.Date(from)-1,as.Date(to),by="day")
    a <- as.numeric(d - as.Date("2020-01-01")) + 20
    xts::xts(cbind(Open=a, High=a+1, Low=a-1, Close=a, Adjusted=a/2), order.by=d)
  }
  local_mocked_bindings(.pt_yahoo_request=fake_get, .package="PortfolioTesteR")
  a <- sql_adapter(db, "SIM01", "2020-01-06","2020-01-08")
  expect_equal(a$SIM01, 25:27)
  expect_identical(requests, "SIM01 2020-01-06 2020-01-09")
  expect_equal(load_market_prices(db)$Date, as.Date("2020-01-06")+0:2)
  b <- sql_adapter(db, "SIM01", "2020-01-05","2020-01-10")
  expect_equal(requests[2:3], c("SIM01 2020-01-05 2020-01-06",
                                "SIM01 2020-01-09 2020-01-11"))
  expect_equal(b$SIM01, 24:29)
  expect_equal(sql_adapter(db,"SIM01","2020-01-06","2020-01-07")$SIM01,25:26)
  expect_equal(sql_adapter(db,"SIM01","2020-01-15","2020-01-15")$SIM01,34)
  expect_identical(requests[4], "SIM01 2020-01-15 2020-01-16")
  expect_equal(nrow(load_market_prices(db)),7L)
  expect_length(requests,4)
})

test_that("sector matching follows actual downloaded columns and reports every missing match", {
  page <- function(url) data.frame(
    Symbol=c("AA.B","CC","DD"), Security=c("A","C","D"),
    "GICS Sector"=c("Tech","Finance",""), "GICS Sub-Industry"=c("A","B","C"),
    check.names=FALSE)
  local_mocked_bindings(.pt_constituents=page,.package="PortfolioTesteR")
  x <- data.frame(Date=as.Date("2024-01-01"),cc=9,AA.B=10)
  m <- download_sp500_sectors(prices=x)
  expect_identical(m$Symbol,names(x)[-1])
  expect_equal(m$Sector,c("Finance","Tech"))
  expect_error(download_sp500_sectors("CC",prices=x),"either")
  x$UNKNOWN <- 10
  x$DD <- 11
  expect_error(download_sp500_sectors(prices=x),"UNKNOWN, DD")
  expect_error(download_sp500_sectors(), "DD")
  x[["AA-B"]] <- 5
  expect_error(download_sp500_sectors(prices=x),"same ticker")
})
