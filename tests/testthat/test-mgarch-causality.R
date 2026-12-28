# Optional integration checks: real fits on a small, fixed bundled-price panel.
# Uses bundled data without downloads or model substitution.
check_mgarch_forecast_timing <- function(model, method) {
  prior_seed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (is.null(prior_seed)) {
      if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
        rm(".Random.seed", envir = .GlobalEnv)
    } else assign(".Random.seed", prior_seed, envir = .GlobalEnv)
  }, add = TRUE)

  fixture <- new.env(parent = emptyenv())
  utils::data("sample_prices_daily", package = "PortfolioTesteR", envir = fixture)
  prices <- as.data.frame(fixture$sample_prices_daily)[
    1:146, c("Date", "SIM01", "SIM02", "SIM03")
  ]
  run_forecast <- function(panel) {
    set.seed(20261211)
    forecast_covariance(
      panel, model = model, lookback_periods = 126,
      refit_every = "yearly", forecast_every = "each",
      fit_control = if (method == "gogarch") list(stabilization = TRUE) else list()
    )
  }

  full <- run_forecast(prices)
  prefix <- run_forecast(prices[1:136, ])
  changed <- prices
  changed[137:146, 2:4] <- changed[137:146, 2:4] * 1.3
  perturbed <- run_forecast(changed)

  # Shape/date checks prevent an empty or shifted output from passing vacuously.
  expect_identical(full$method, method)
  expect_identical(full$dates, prices$Date[127:146])
  expect_identical(prefix$dates, prices$Date[127:136])
  expect_identical(perturbed$dates, full$dates)
  expect_length(full$matrices, 20L)
  expect_length(prefix$matrices, 10L)
  expect_length(perturbed$matrices, 20L)

  earlier <- unlist(full$matrices[1:10])
  expect_lt(max(abs(earlier - unlist(prefix$matrices))), 1e-10,
            label = "Change in earlier forecasts after removing future observations")
  expect_lt(max(abs(earlier - unlist(perturbed$matrices[1:10]))), 1e-10,
            label = "Change in earlier forecasts after changing future observations")
  expect_identical(full$fitted_through, rep(prices$Date[127], 20L))
  expect_true(all(full$fitted_through <= full$dates))
  expect_identical(full$refit_dates, prices$Date[127])
  expect_gt(max(abs(full$matrices[[1]] - full$matrices[[5]])), 1e-10,
            label = "Forecast update after new observations without a refit")
}

test_that("DCC forecasts exclude future observations from earlier forecasts", {
  skip_if_not_installed("rmgarch")
  skip_if_not_installed("rugarch")
  skip_if_not_installed("xts")

  marginal <- rugarch::ugarchspec(
    mean.model = list(armaOrder = c(0, 0), include.mean = FALSE),
    variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
    distribution.model = "norm"
  )
  model <- rmgarch::dccspec(
    uspec = rugarch::multispec(replicate(3, marginal)),
    dccOrder = c(1, 1), distribution = "mvnorm"
  )
  check_mgarch_forecast_timing(model, "dcc")
})

test_that("GO-GARCH forecasts exclude future observations from earlier forecasts", {
  skip_if_not_installed("rmgarch")
  skip_if_not_installed("rugarch")
  skip_if_not_installed("xts")

  model <- rmgarch::gogarchspec(
    mean.model = list(model = "constant"),
    variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
    distribution.model = "mvnorm", ica = "fastica"
  )
  check_mgarch_forecast_timing(model, "gogarch")
})
