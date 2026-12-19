test_that("new_prepare_estimation", {
  ts_data <- simulated_data$ts_data
  sys_eq <- simulated_data$sys_eq
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  # one endogenous series ends earlier than the others
  variable <- sys_eq$endogenous_variables[1]
  ts_data[[variable]] <- stats::window(ts_data[[variable]], end = c(2021, 4))

  out <- new_prepare_estimation(ts_data, sys_eq, dates,
    fill_method = "median"
  )

  expect_length(out, 5)
  expect_named(out$observed_end, sys_eq$endogenous_variables)
  expect_equal(out$observed_end[[variable]], 2021.75)
})

test_that("validate_estimation_dates stops when estimation dates are missing", {
  dates <- list()

  expect_error(
    koma:::validate_estimation_dates(dates),
    "dates\\$estimation"
  )
})

test_that("validate_estimation_dates stops when start is after end", {
  dates <- list(
    estimation = list(start = c(2020, 2), end = c(2019, 4))
  )

  expect_error(
    koma:::validate_estimation_dates(dates),
    "start.*before.*end"
  )
})

test_that("validate_estimation_dates stops on invalid estimation date format", {
  dates <- list(
    estimation = list(start = c(2020, 5), end = c(2021, 1))
  )

  expect_error(
    koma:::validate_estimation_dates(dates),
    "period must be between 1 and 4"
  )
})

test_that("estimate correctly estimates model", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ gdp + consumption.L(1:2),
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  # Test 1: Case estimates the SEM (with only 200 draws per equation)
  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_length(out, 9)
  expect_identical(
    names(out$estimates),
    c(
      "consumption", "investment", "current_account", "manufacturing",
      "service"
    )
  )
  # We expect estimates to contain 100 draws because of the 200 set, the first
  # half is discarded.
  expect_length(out$estimates$consumption[["beta_jw"]], 100)
  expect_true(inherits(out, "koma_estimate"))

  format(out)
  print(out)

  ## Default - Returns summary statistics.
  result_summary <- summary(out, variables = "consumption", use_texreg = FALSE)
  expected_summary <- koma:::summary_statistics(
    "consumption", out$estimates, out$sys_eq
  )
  expect_s3_class(result_summary, "koma_summary")
  expect_equal(result_summary$stats, expected_summary)
  expect_identical(result_summary$variables, "consumption")

  if (requireNamespace("texreg", quietly = TRUE)) {
    result_summary <- summary(
      out,
      variables = "consumption",
      use_texreg = TRUE
    )

    expected_texreg <- koma:::summary_statistics(
      "consumption", out$estimates, out$sys_eq
    )$consumption

    tol <- if (Sys.getenv("CI") == "true") 1e-1 else 1e-9
    expect_s3_class(result_summary, "koma_texreg")
    expect_equal(attr(result_summary, "koma_digits"), 2)
    expect_match(attr(result_summary, "koma_custom_note"), "Posterior mean")
    expect_equal(
      result_summary$consumption@coef.names,
      expected_texreg$coef.names
    )
    expect_equal(
      result_summary$consumption@coef,
      expected_texreg$coef,
      tolerance = tol
    )
    expect_equal(
      result_summary$consumption@ci.low,
      expected_texreg$ci.low,
      tolerance = tol
    )
    expect_equal(
      result_summary$consumption@ci.up,
      expected_texreg$ci.up,
      tolerance = tol
    )
    expect_equal(result_summary$consumption@model.name, "KOMA")
    expect_equal(
      length(result_summary$consumption@pvalues),
      length(expected_texreg$coef)
    )
  }
})

test_that("estimate with a lagged identity series", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  # gdp is an identity (defined via `==`), but consumption references it as
  # a lag, i.e. gdp.L(1) instead of the contemporaneous gdp.
  # Note: manufacturing and service (the identity's components) deliberately
  # don't use their own lag elsewhere in the system - since gdp is an exact
  # (noise-free) linear combination of them, doing so would make gdp.L(1)
  # perfectly collinear with manufacturing.L(1)/service.L(1) in x_matrix.
  equations <-
    "consumption ~ gdp.L(1) + consumption.L(1),
    investment ~ investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ world_gdp,
    service ~ population,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  # gdp remains an identity, and its lag is picked up as predetermined
  expect_true("gdp" %in% names(sys_eq$identities))
  expect_true("gdp.L(1)" %in% sys_eq$predetermined_variables)

  ts_data <- simulated_data$ts_data

  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_true(inherits(out, "koma_estimate"))
  expect_identical(
    names(out$estimates),
    c(
      "consumption", "investment", "current_account", "manufacturing",
      "service"
    )
  )
  # constant + gdp.L(1) + consumption.L(1) = 3 coefficients
  expect_equal(length(out$estimates$consumption[["beta_jw"]][[1]]), 3)

  # the identity's series was correctly lagged: x_matrix's gdp.L(1) at time t
  # matches y_matrix's gdp at time t - 1
  n <- nrow(out$y_matrix)
  expect_equal(
    unname(out$x_matrix[2:n, "gdp.L(1)"]),
    unname(out$y_matrix[1:(n - 1), "gdp"])
  )
})

test_that("estimate correctly returns when parallel", {
  skip_on_cran()
  skip_if_not_installed(c("parallelly", "future"))

  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ gdp + consumption.L(1) + consumption.L(2),
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  workers <- parallelly::availableCores(omit = 1)
  old_plan <- future::plan()
  on.exit(future::plan(old_plan), add = TRUE)

  if (Sys.info()[["sysname"]] == "Darwin" || .Platform$OS.type != "unix") {
    future::plan(future::multisession, workers = workers)
  } else {
    future::plan(future::multicore, workers = workers)
  }

  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_length(out, 9)
  expect_identical(
    names(out$estimates),
    c(
      "consumption", "investment", "current_account", "manufacturing",
      "service"
    )
  )
  expect_true(inherits(out, "koma_estimate"))
})

test_that("estimate works for ragged edge", {
  skip_on_cran()
  # mock readline function always return "y"
  responses <- c("y", "median")
  response_ix <- 0
  testthat::local_mocked_bindings(
    readline = function(...) {
      response_ix <<- response_ix + 1
      responses[[((response_ix - 1) %% length(responses)) + 1]]
    },
    .package = "base"
  )

  dates <- list(estimation = list(), forecast = list(), current = NULL)
  dates$current <- c(2023, 2)
  dates$estimation$start <- c(1996, 1)
  dates$estimation$end <- c(2019, 4)

  equations <- "consumption ~ gdp + consumption.L(1) + interest_rate,
investment ~ gdp + investment.L(1) + interest_rate,
exports ~ world_gdp + exchange_rate + exports.L(1),
imports ~ gdp + exchange_rate + imports.L(1),
gdp == 0.64*consumption + 0.27*investment + 0.57*exports - 0.48*imports"

  exogenous_variables <- c("interest_rate", "world_gdp", "exchange_rate")
  sys_eq <- system_of_equations(equations, exogenous_variables)

  series <- unique(c(sys_eq$endogenous_variables, sys_eq$exogenous_variables))
  ts_data <- small_open_economy[series]
  ts_data <- lapply(ts_data, function(x) {
    as_ets(x, series_type = "level", method = "diff_log")
  })
  ts_data$interest_rate <- as_ets(
    ts_data$interest_rate,
    series_type = "rate",
    method = "none"
  )

  # truncate data and add to ts_data
  ts_data_investment <- stats::window(ts_data$investment,
    end = c(2019, 3)
  )
  ts_data$investment <- ts_data_investment
  ts_data_gdp <- stats::window(ts_data$gdp,
    end = c(2019, 2)
  )
  ts_data$gdp <- ts_data_gdp

  suppressWarnings(
    result <- withr::with_seed(
      7,
      estimate(ts_data, sys_eq, dates,
        options = list(
          gibbs = list(ndraws = 200),
          fill = list(method = "median")
        )
      )
    )
  )

  # y and x matrices and current account and investment time series should
  # range from estimation start date to one quarter before forecast start date
  expected_time <- stats::ts(seq(from = 1996.00, to = 2019.75, by = 0.25),
    start = 1996.00, frequency = 4
  )
  expect_identical(stats::time(result$y_matrix), expected_time)
  expect_identical(stats::time(result$x_matrix), expected_time)

  expect_identical(
    stats::time(result$ts_data$gdp),
    stats::ts(seq(from = 1990.50, to = 2019.75, by = 0.25),
      start = 1990.50, frequency = 4
    )
  )
  expect_identical(
    stats::time(result$ts_data$investment),
    stats::ts(seq(from = 1980.25, to = 2019.75, by = 0.25),
      start = 1980.25, frequency = 4
    )
  )
})

test_that("estimate throws error if model is unidentified", {
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ gdp + consumption.L(1) + consumption.L(2),
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ service + world_gdp,
    service ~ manufacturing + gdp,
    gdp == 0.5*manufacturing + 0.5*service "

  exogenous_variables <- c("real_interest_rate", "world_gdp")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  expect_error(
    estimate(ts_data, sys_eq, dates),
    "Model identification error: rank"
  )
})

test_that("summary works correctly", {
  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  result_summary <- summary(out_estimation, use_texreg = FALSE)
  expected_summary <- koma:::summary_statistics(
    names(simulated_data$estimates),
    simulated_data$estimates,
    simulated_data$sys_eq
  )
  expect_s3_class(result_summary, "koma_summary")
  expect_equal(result_summary$stats, expected_summary)
  expect_identical(result_summary$variables, names(simulated_data$estimates))
})

test_that("estimate throws error", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ gdp + consumption.L(1) + consumption.L(2),
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  # arguments in ... must be used
  expect_warning(
    estimate(ts_data, sys_eq, dates,
      unused = TRUE, unused2 = 1,
      options = list(gibbs = list(ndraws = 20))
    )
  )

  ts_data <- simulated_data$ts_data
  attr(ts_data$gdp, "method") <- NA

  # type mismatch of sys_eq
  expect_error(
    estimate(ts_data, dates, dates),
    "`sys_eq` must be of class"
  )

  # priors changed by hand to something invalid
  invalid_sys_eq <- sys_eq
  invalid_sys_eq$priors[[1]]$gdp <- list(0.4, -0.1)
  expect_error(
    estimate(ts_data, invalid_sys_eq, dates),
    "Invalid priors"
  )

  # y_matrix or x_matrix contain NA values (move estimation start and warn)
  equations <-
    "real_interest_rate ~ gdp + service,
    investment ~  investment.L(1) + world_gdp"

  exogenous_variables <- c("world_gdp", "gdp", "service")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data
  ts_data$investment[1] <- NA
  attr(ts_data$real_interest_rate, "method") <- "none"
  dates$estimation$start <- c(1975, 1)
  expect_warning(
    estimate(ts_data, sys_eq, dates),
    "Estimation start moved to"
  )
})

test_that("estimate errors on too few degrees of freedom for flat priors", {
  # K = 10 regressors and T = 11 observations leave T - K = 1 degree of
  # freedom, too few for equations with an endogenous regressor.
  dates <- list(estimation = list(start = c(2000, 1), end = c(2002, 3)))

  expect_error(
    estimate(simulated_data$ts_data, simulated_data$sys_eq, dates),
    "degrees of freedom"
  )

  err <- tryCatch(
    estimate(simulated_data$ts_data, simulated_data$sys_eq, dates),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "consumption")
  expect_match(err, "service")
  expect_no_match(err, "manufacturing")
})

test_that("estimate warns that dates$dynamic_weights is deprecated", {
  dates <- list(
    estimation = list(start = c(2000, 1), end = c(2002, 3)),
    dynamic_weights = list(start = c(2000, 1), end = c(2002, 3))
  )

  # Stops after the warning, before the sampler.
  expect_warning(
    expect_error(
      estimate(simulated_data$ts_data, simulated_data$sys_eq, dates),
      "degrees of freedom"
    ),
    class = "lifecycle_warning_deprecated"
  )
})

test_that("estimate passes dates$weights to the identity weights", {
  period <- NULL
  local_mocked_bindings(
    get_seq_weights = function(ts_data, identities, period = NULL) {
      period <<- period
      stop("weights called")
    }
  )
  dates <- list(
    estimation = list(start = c(1977, 1), end = c(2018, 4)),
    weights = c(2017, 1)
  )

  expect_error(
    estimate(simulated_data$ts_data, simulated_data$sys_eq, dates),
    "weights called"
  )
  expect_identical(period, c(2017, 1))
})

test_that("estimate errors on more regressors than observations", {
  # Before, this failed as a rank deficiency without naming any variables.
  dates <- list(estimation = list(start = c(2000, 1), end = c(2002, 1)))

  expect_error(
    estimate(simulated_data$ts_data, simulated_data$sys_eq, dates),
    "9 observations minus 10 regressors"
  )
})

test_that("missing series in ts_data", {
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ gdp + consumption.L(1) + consumption.L(2),
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data
  # missing variables in ts_data
  ts_data$gdp <- NULL

  expect_error(
    estimate(ts_data, sys_eq, dates),
    "The following series are missing in `ts_data`"
  )
})

test_that("dates not provided", {
  equations <-
    "consumption ~ gdp + consumption.L(1) + consumption.L(2),
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == (nom_manufacturing)*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data
  ts_data$nom_manufacturing <- ts_data$gdp

  # no dates
  dates <- list()
  expect_error(
    estimate(ts_data, sys_eq, dates),
    "Invalid"
  )

  # incomplete estimation dates
  dates <- list(estimation = list(
    end = c(2019, 4)
  ))
  expect_error(
    estimate(ts_data, sys_eq, dates),
    "Invalid"
  )
})

test_that("print", {
  equations <-
    "consumption ~ gdp + consumption.L(1) + consumption.L(2),
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == (nom_consumption/nom_gdp)*consumption - (nom_service/nom_gdp)*service"

  # Vector of exogenous variables
  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)
  sys_eq$identities$gdp$weights$theta_gamma6_1 <- 1
  sys_eq$identities$gdp$weights$theta_gamma6_5 <- -0.1

  x <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = sys_eq
    ),
    class = "koma_estimate"
  )

  output <- testthat::capture_output(result <- print(x))
  expect_match(output, "consumption", fixed = TRUE)
  expect_true(inherits(result, "koma_estimate"))
})

test_that("estimate ignores `estimates` and estimates the full model", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))
  exogenous_variables <- c("world_gdp", "population")
  ts_data <- simulated_data$ts_data
  options <- list(gibbs = list(ndraws = 200))

  sys_eq <- system_of_equations(
    "consumption ~ gdp + consumption.L(1),
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service",
    exogenous_variables
  )
  previous <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = options)
  )

  # consumption drops its contemporaneous endogenous regressor
  sys_eq <- system_of_equations(
    "consumption ~ consumption.L(1),
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service",
    exogenous_variables
  )
  expect_warning(
    out <- withr::with_seed(
      7,
      estimate(ts_data, sys_eq, dates, options = options, estimates = previous)
    ),
    "ignored"
  )
  fresh <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = options)
  )

  expect_equal(out$estimates, fresh$estimates)
  expect_false(isTRUE(all.equal(
    out$estimates$consumption, previous$estimates$consumption
  )))
})

test_that("estimate correctly estimates model with informative priors", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ {0,1000}constant + {4,0.1}gdp + {9,0.001}consumption.L(1) + {0,1000}consumption.L(2) + {3,0.001},
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  # Test 1: Case estimates the SEM (with only 200 draws per equation)
  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_length(out, 9)
  expect_identical(
    names(out$estimates),
    c(
      "consumption", "investment", "current_account", "manufacturing",
      "service"
    )
  )

  result_summary <- summary(out, variables = "consumption", use_texreg = FALSE)
  coef <- result_summary$stats$consumption$coef

  # gdp coefficient expected at 4
  expect_equal(coef[["gdp"]], 4, tolerance = 0.5)
  # consumption.L(1) coefficient expected at 9 with smaller variance
  expect_equal(coef[["consumption.L(1)"]], 9, tolerance = 0.2)
})

test_that("estimate with informative priors, that are too far from true value", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  # here setting prior mean of gdp to 1000 with very high certainty
  equations <-
    "consumption ~ {0,1000}constant + {1000,0.00001}gdp + {9,0.001}consumption.L(1) + {0,1000}consumption.L(2) + {3,0.001},
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  # Test 1: Case estimates the SEM (with only 200 draws per equation)
  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_length(out, 9)
  expect_identical(
    names(out$estimates),
    c(
      "consumption", "investment", "current_account", "manufacturing",
      "service"
    )
  )

  # The chain starts at the data optimum, far from the prior mean. It must not
  # freeze there: MCMC steps are accepted and gdp moves towards the prior.
  # 200 draws are far too few to reach 1000.
  expect_gt(mean(out$estimates$consumption$count_accepted), 0)
  expect_gt(median(unlist(out$estimates$consumption$gamma_jw)), 5)
})

test_that("estimate with no gamma parameters", {
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population"

  exogenous_variables <- c("world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  # Test 1: Case estimates the SEM (with only 200 draws per equation)
  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_length(out, 9)
  expect_identical(
    names(out$estimates),
    c("manufacturing", "service")
  )
  expect_true(inherits(out, "koma_estimate"))
  expect_length(out$estimates$manufacturing[["beta_jw"]], 100)
  expect_length(out$estimates$service[["beta_jw"]], 100)
})

test_that("estimate with only one exogenous variable", {
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "manufacturing ~ -1 + world_gdp,
    service ~ -1 + population"
  exogenous_variables <- c("world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  # Test 1: Case estimates the SEM (with only 200 draws per equation)
  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_length(out, 9)
  expect_identical(
    names(out$estimates),
    c("manufacturing", "service")
  )
  expect_true(inherits(out, "koma_estimate"))
  expect_length(out$estimates$manufacturing[["beta_jw"]], 100)
  expect_length(out$estimates$service[["beta_jw"]], 100)

  # Case: informative
  equations <-
    "manufacturing ~ -1 + {0.5,0.001}world_gdp,
    service ~ -1 population"
  exogenous_variables <- c("world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_length(out, 9)
  expect_identical(
    names(out$estimates),
    c("manufacturing", "service")
  )
  expect_true(inherits(out, "koma_estimate"))
  expect_length(out$estimates$manufacturing[["beta_jw"]], 100)
  expect_length(out$estimates$service[["beta_jw"]], 100)
})

test_that("estimate with only one equation", {
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <- "manufacturing ~ world_gdp"
  exogenous_variables <- c("world_gdp")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  # Test 1: Case estimates the SEM (with only 200 draws per equation)
  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_length(out, 9)
  expect_identical(names(out$estimates), c("manufacturing"))
  expect_true(inherits(out, "koma_estimate"))
  expect_length(out$estimates$manufacturing[["beta_jw"]], 100)

  # Case: informative
  equations <- "manufacturing ~ {0,1000}constant + world_gdp"
  exogenous_variables <- c("world_gdp")

  sys_eq <- system_of_equations(equations, exogenous_variables)
  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_length(out, 9)
  expect_identical(names(out$estimates), c("manufacturing"))
  expect_true(inherits(out, "koma_estimate"))
  expect_length(out$estimates$manufacturing[["beta_jw"]], 100)
})

test_that("estimate an AR(1) model", {
  skip_on_cran()
  # Case: AR(1) model
  equations <- "manufacturing ~ -1 + manufacturing.L(1)"
  exogenous_variables <- c()

  sys_eq <- system_of_equations(equations, exogenous_variables)

  # Generate AR(1) process
  n <- 200 # Number of observations
  phi <- 0.8 # AR(1) coefficient
  sigma <- 1 # Standard deviation of white noise
  epsilon <- withr::with_seed(7, rnorm(n, mean = 0, sd = sigma))
  y <- numeric(n) # Initialize time series

  y[1] <- epsilon[1]
  for (t in 2:n) {
    y[t] <- phi * y[t - 1] + epsilon[t]
  }

  ts_data <- list(manufacturing = ets(y, start = c(1970, 1), frequency = 4, series_type = "rate", method = "percentage"))

  dates <- list(estimation = list(
    start = c(1971, 1),
    end = c(2019, 4)
  ))

  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates)
  )

  result <- extract_estimates_from_draws(sys_eq, out$estimates, central_tendency = "mean")
  expect_equal(
    result$gamma_matrix[[1, 1]],
    1
  )
  expect_equal(
    result$beta_matrix[[1, 1]],
    0
  )
  expect_equal(
    result$beta_matrix[[2, 1]],
    phi,
    tolerance = 0.1
  )
  expect_equal(
    result$sigma_matrix[[1, 1]],
    sigma,
    tolerance = 0.1
  )

  # Case: AR(1) model with informative prior
  equations <- "manufacturing ~ -1 + {0,1000}manufacturing.L(1) + {1, 5}"
  exogenous_variables <- c()

  sys_eq <- system_of_equations(equations, exogenous_variables)

  out <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates)
  )

  result <- extract_estimates_from_draws(sys_eq, out$estimates, central_tendency = "mean")
  expect_equal(
    result$gamma_matrix[[1, 1]],
    1
  )
  expect_equal(
    result$beta_matrix[[1, 1]],
    0
  )
  expect_equal(
    result$beta_matrix[[2, 1]],
    phi,
    tolerance = 0.1
  )
  expect_equal(
    result$sigma_matrix[[1, 1]],
    sigma,
    tolerance = 0.1
  )
})

test_that("estimate with equation specific tau", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ {0,1000}constant + {4,0.1}gdp + {9,0.001}consumption.L(1) + {0,1000}consumption.L(2) + {3,0.001} [tau = 1.9],
    investment ~ gdp + current_account + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  estimates_1 <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates,
      options = list(gibbs = list(ndraws = 2000))
    )
  )

  expect_equal(estimates_1$gibbs_specifications$consumption$tau, 1.9)
  expect_equal(estimates_1$gibbs_specifications$investment$tau, 1.1)

  equations <-
    "consumption ~ {0,1000}constant + {4,0.1}gdp + {9,0.001}consumption.L(1) + {0,1000}consumption.L(2) + {3,0.001} [tau = 1.1],
    investment ~ gdp + current_account + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  estimates_2 <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates,
      options = list(gibbs = list(ndraws = 200))
    )
  )

  # lower acceptance rate for smaller tau (case specific)
  expect_true(mean(estimates_1$estimates$consumption$count_accepted) < mean(estimates_2$estimates$consumption$count_accepted))
})

test_that("estimate with equation specific gibbs options", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ {0,1000}constant + {4,0.1}gdp + {9,0.001}consumption.L(1) + {0,1000}consumption.L(2) + {3,0.001} [tau = 0.9],
    investment ~ gdp + current_account + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp [ndraws = 1000, tau = 1.2],
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  estimates <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates,
      options = list(gibbs = list(ndraws = 200))
    )
  )

  expected_result <- list(
    consumption = set_gibbs_spec(ndraws = 200, tau = 0.9),
    investment = set_gibbs_spec(ndraws = 200),
    current_account = set_gibbs_spec(ndraws = 1000, tau = 1.2),
    manufacturing = set_gibbs_spec(ndraws = 200),
    service = set_gibbs_spec(ndraws = 200)
  )
  expect_equal(estimates$gibbs_specifications, expected_result)

  expect_equal(length(estimates$estimates$current_account$beta_jw), 500)
  expect_equal(length(estimates$estimates$consumption$beta_jw), 100)
})

test_that("estimate, accpetance probability", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ {0,1000}constant + {4,0.1}gdp + {9,0.001}consumption.L(1) + {0,1000}consumption.L(2) + {3,0.001} [ndraws = 200, acceptance_prob = c(0.2, 0.75)],
    investment ~ gdp + current_account + investment.L(1) + real_interest_rate [acceptance_prob = c(0.3, 0.5)],
    current_account ~ current_account.L(1) + world_gdp [tau = 1.2],
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp [acceptance_prob = c(0.5, 0.5)],
    gdp == 0.5*manufacturing + 0.5*service"

  # in the above SEM, we force trigger the warning that the acceptance
  # probability is not in the range for service

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  estimates <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates,
      options = list(gibbs = list(ndraws = 500))
    )
  )

  expected_result <- list(
    consumption = set_gibbs_spec(ndraws = 200),
    investment = set_gibbs_spec(ndraws = 500),
    current_account = set_gibbs_spec(ndraws = 500, tau = 1.2),
    manufacturing = set_gibbs_spec(ndraws = 500),
    service = set_gibbs_spec(ndraws = 500)
  )
  expect_equal(estimates$gibbs_specifications, expected_result)
})

test_that("estimate, ts provided instead of ets", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ gdp + consumption.L(1:2),
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- lapply(simulated_data$ts_data, as.ts)

  expect_warning(
    result <- withr::with_seed(
      7,
      estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
    ),
    "rate/level transformation is applied"
  )

  expect_s3_class(result, "koma_estimate")
  expect_setequal(result$plain_ts_names, names(ts_data))
  expect_true(all(sapply(result$ts_data, inherits, "koma_ts")))
})

test_that("estimate leaves koma_ts input untouched and reports no plain ts names", {
  skip_on_cran()
  dates <- list(estimation = list(
    start = c(1977, 1),
    end = c(2019, 4)
  ))

  equations <-
    "consumption ~ gdp + consumption.L(1:2),
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  ts_data <- simulated_data$ts_data

  result <- withr::with_seed(
    7,
    estimate(ts_data, sys_eq, dates, options = list(gibbs = list(ndraws = 200)))
  )

  expect_length(result$plain_ts_names, 0)
})

test_that("convert_ts_data_to_ets tags plain ts as rate and none and warns", {
  ts_data <- lapply(simulated_data$ts_data[c("consumption", "manufacturing", "service")], as.ts)

  expect_warning(
    result <- koma:::convert_ts_data_to_ets(ts_data),
    "rate/level transformation is applied"
  )

  expect_true(all(sapply(result, inherits, "koma_ts")))
  for (series in result) {
    expect_identical(attr(series, "series_type"), "rate")
    expect_identical(attr(series, "method"), "none")
  }
})

test_that("convert_ts_data_to_ets leaves koma_ts elements untouched", {
  ts_data <- simulated_data$ts_data[c("consumption", "manufacturing")]

  result <- koma:::convert_ts_data_to_ets(ts_data)

  expect_identical(result, ts_data)
})

test_that("extract.koma_estimate returns texreg objects", {
  skip_if_not_installed("texreg")

  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  extracted <- texreg::extract(out_estimation)
  expect_type(extracted, "list")
  expect_true(all(names(simulated_data$estimates) %in% names(extracted)))
  expect_true(inherits(extracted$consumption, "texreg"))

  expected <- koma:::summary_statistics(
    "consumption",
    simulated_data$estimates,
    simulated_data$sys_eq
  )$consumption

  tol <- if (Sys.getenv("CI") == "true") 1e-1 else 1e-9
  expect_equal(extracted$consumption@coef.names, expected$coef.names)
  expect_equal(extracted$consumption@coef, expected$coef, tolerance = tol)
  expect_equal(extracted$consumption@ci.low, expected$ci.low, tolerance = tol)
  expect_equal(extracted$consumption@ci.up, expected$ci.up, tolerance = tol)
  expect_equal(length(extracted$consumption@pvalues), length(expected$coef))
  expect_equal(extracted$consumption@model.name, "KOMA")

  extracted_one <- texreg::extract(out_estimation, variables = "consumption")
  expect_true(inherits(extracted_one, "texreg"))
  expect_equal(extracted_one@coef, expected$coef, tolerance = tol)
})

test_that("summary errors when texreg missing and use_texreg TRUE", {
  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  expect_error(
    testthat::with_mocked_bindings(
      summary(out_estimation, use_texreg = TRUE),
      check_texreg_installed = function() FALSE,
      .env = environment(summary.koma_estimate)
    ),
    "texreg"
  )
})

test_that("summary falls back to non-texreg output when texreg missing", {
  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  expect_warning(
    testthat::with_mocked_bindings(
      summary(out_estimation),
      check_texreg_installed = function() FALSE,
      .env = environment(summary.koma_estimate)
    ),
    "texreg"
  )

  result_summary <-
    testthat::with_mocked_bindings(
      suppressWarnings(summary(out_estimation)),
      check_texreg_installed = function() FALSE,
      .env = environment(summary.koma_estimate)
    )

  expected_summary <- koma:::summary_statistics(
    names(simulated_data$estimates),
    simulated_data$estimates,
    simulated_data$sys_eq
  )
  expect_s3_class(result_summary, "koma_summary")
  expect_equal(result_summary$stats, expected_summary)
})

test_that("summary.koma_estimate, change bounds", {
  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  capture_summary <- function(...) {
    testthat::capture_output(
      suppressWarnings(
        testthat::with_mocked_bindings(
          print(summary(out_estimation, ...)),
          check_texreg_installed = function() FALSE,
          .env = environment(summary.koma_estimate)
        )
      )
    )
  }

  # default should match
  out_default <- capture_summary()
  out_default_explicit <- capture_summary(ci_low = 5, ci_up = 95)
  out_changed <- capture_summary(ci_low = 1, ci_up = 90)

  expect_true(identical(out_default, out_default_explicit))
  expect_false(identical(out_default, out_changed))
})

test_that("summary.koma_estimate, respects digits", {
  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  capture_summary <- function(...) {
    testthat::capture_output(
      suppressWarnings(
        testthat::with_mocked_bindings(
          print(summary(out_estimation, ...)),
          check_texreg_installed = function() FALSE,
          .env = environment(summary.koma_estimate)
        )
      )
    )
  }

  out2 <- capture_summary(variables = "consumption", digits = 2)
  out4 <- capture_summary(variables = "consumption", digits = 4)

  expect_match(out2, "1.83", fixed = TRUE)
  expect_match(out4, "1.8296", fixed = TRUE)
  expect_false(identical(out2, out4))
})

test_that("summary.koma_estimate respects digits in texreg output", {
  skip_if_not_installed("texreg")
  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  out_texreg <- expect_no_warning(
    testthat::capture_output(
      testthat::with_mocked_bindings(
        print(summary(
          out_estimation,
          variables = "consumption",
          digits = 5,
          use_texreg = TRUE
        )),
        check_texreg_installed = function() TRUE,
        .env = environment(summary.koma_estimate)
      )
    )
  )
  expect_match(out_texreg, "1.82956", fixed = TRUE)
})

test_that("summary.koma_estimate errors when texreg missing", {
  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  expect_error(
    testthat::with_mocked_bindings(
      print(summary(
        out_estimation,
        variables = "consumption",
        digits = 5,
        use_texreg = TRUE
      )),
      check_texreg_installed = function() FALSE,
      .env = environment(summary.koma_estimate)
    ),
    "texreg"
  )
})

test_that("summary.koma_estimate forwards texreg args", {
  skip_if_not_installed("texreg")

  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  out_texreg <- testthat::with_mocked_bindings(
    summary(
      out_estimation,
      variables = "consumption",
      use_texreg = TRUE,
      omit.coef = "constant"
    ),
    check_texreg_installed = function() TRUE,
    .env = environment(summary.koma_estimate)
  )
  expect_s3_class(out_texreg, "koma_texreg")
  expect_equal(attr(out_texreg, "koma_texreg_args")$omit.coef, "constant")
  # print omits constant coef
  expect_false(any(grepl("constant", capture.output(out_texreg))))
})

test_that("print.koma_estimate filters variables", {
  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  output <- testthat::capture_output(
    print(out_estimation, variables = c("consumption", "investment"))
  )

  expect_match(output, "consumption", fixed = TRUE)
  expect_match(output, "investment", fixed = TRUE)
  expect_no_match(output, "service")

  expect_error(
    print(out_estimation, variables = "does_not_exist"),
    "not part of this estimate"
  )
})

test_that("print.koma_estimate, respects digits", {
  out_estimation <- structure(
    list(
      estimates = simulated_data$estimates,
      sys_eq = simulated_data$sys_eq
    ),
    class = "koma_estimate"
  )

  out2 <- testthat::capture_output(
    print(out_estimation, variables = "consumption", digits = 2)
  )

  out4 <- testthat::capture_output(
    print(out_estimation, variables = "consumption", digits = 4)
  )

  expect_match(out2, "0.36", fixed = TRUE)
  expect_match(out4, "0.3562", fixed = TRUE)
  expect_false(identical(out2, out4))
})

test_that("format.koma_estimate avoids substring replacement", {
  equations <- "y ~ world_gdp + y.L(1) + world_gdp_level.L(1),
  world_gdp_level == 1*world_gdp + 1*world_gdp_level.L(1)"
  sys_eq <- system_of_equations(equations, exogenous_variables = "world_gdp")

  beta_draws <- replicate(5, c(1.1, 0.5, 0.3, 2.0), simplify = FALSE)
  gamma_draws <- replicate(5, NA_real_, simplify = FALSE)

  estimates <- list(
    y = list(beta_jw = beta_draws, gamma_jw = gamma_draws)
  )

  est <- structure(
    list(estimates = estimates, sys_eq = sys_eq),
    class = "koma_estimate"
  )

  formatted <- cli::ansi_strip(paste(format(est), collapse = "\n"))

  expect_match(
    formatted,
    "0\\.3\\s*\\*\\s*world_gdp_level\\.L\\(1\\)"
  )
  expect_false(grepl(
    "0\\.3\\s*\\*\\s*2\\s*\\*\\s*world_gdp_level\\.L\\(1\\)",
    formatted
  ))
})

test_that("format.koma_estimate shows the numeric identity weights", {
  equations <- "y ~ x + y.L(1),
  z == (nom_y/nom_z)*y + (nom_x/nom_z)*x"
  sys_eq <- system_of_equations(equations, exogenous_variables = "x")
  # estimate() replaces the weight expressions by their values
  sys_eq$identities$z$weights <- list(theta_gamma2_1 = 0.6, theta_beta2_3 = 0.4)

  estimates <- list(
    y = list(
      beta_jw = replicate(5, c(1.1, 0.5, 0.3), simplify = FALSE),
      gamma_jw = replicate(5, NA_real_, simplify = FALSE)
    )
  )
  est <- structure(
    list(estimates = estimates, sys_eq = sys_eq),
    class = "koma_estimate"
  )

  formatted <- cli::ansi_strip(paste(format(est), collapse = "\n"))

  expect_match(formatted, "0\\.6\\s*\\*\\s*y\\b")
  expect_match(formatted, "0\\.4\\s*\\*\\s*x\\b")
  expect_no_match(formatted, "nom_")
})

test_that("identity equations can be placed anywhere in the system, not only last", {
  skip_on_cran()
  dates <- list(estimation = list(start = c(1977, 1), end = c(2019, 4)))
  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")
  ts_data <- simulated_data$ts_data
  stochastic_vars <- c(
    "consumption", "investment", "current_account", "manufacturing", "service"
  )

  identity_last <-
    "consumption ~ gdp + consumption.L(1:2),
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service"

  identity_interleaved <-
    "consumption ~ gdp + consumption.L(1:2),
    gdp == 0.5*manufacturing + 0.5*service,
    investment ~ gdp + investment.L(1) + real_interest_rate,
    current_account ~ current_account.L(1) + world_gdp,
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp"

  sys_eq_last <- system_of_equations(identity_last, exogenous_variables)
  sys_eq_interleaved <-
    system_of_equations(identity_interleaved, exogenous_variables)

  expect_setequal(sys_eq_last$stochastic_equations, stochastic_vars)
  expect_setequal(sys_eq_interleaved$stochastic_equations, stochastic_vars)
  expect_identical(names(sys_eq_last$identities), "gdp")
  expect_identical(names(sys_eq_interleaved$identities), "gdp")

  expect_true(model_identification(
    sys_eq_interleaved$character_gamma_matrix,
    sys_eq_interleaved$character_beta_matrix,
    sys_eq_interleaved$identities
  ))

  fit_last <- withr::with_seed(
    7,
    estimate(
      ts_data, sys_eq_last, dates,
      options = list(gibbs = list(ndraws = 200))
    )
  )
  fit_interleaved <- withr::with_seed(
    7,
    estimate(
      ts_data, sys_eq_interleaved, dates,
      options = list(gibbs = list(ndraws = 200))
    )
  )

  expect_identical(names(fit_interleaved$estimates), stochastic_vars)
  expect_false(any(vapply(fit_interleaved$estimates, is.null, logical(1))))

  expect_equal(fit_interleaved$estimates, fit_last$estimates)

  summary_last <- summary(fit_last, use_texreg = FALSE)
  summary_interleaved <- summary(fit_interleaved, use_texreg = FALSE)
  expect_s3_class(summary_interleaved, "koma_summary")
  expect_equal(summary_interleaved$stats, summary_last$stats)
})

test_that("estimation progress is reported per Gibbs draw", {
  skip_on_cran()
  dates <- list(estimation = list(start = c(1977, 1), end = c(2019, 4)))
  exogenous_variables <- c("world_gdp", "population")
  ts_data <- simulated_data$ts_data
  options <- list(gibbs = list(ndraws = 302))
  # progressr only signals progress in interactive sessions by default
  withr::local_options(progressr.enable = TRUE)

  # total steps of the progress bar and the amounts reported against it
  record_progress <- function(expr) {
    steps <- NULL
    amounts <- numeric(0)
    withCallingHandlers(expr, progression = function(cnd) {
      if (identical(cnd$type, "initiate")) steps <<- cnd$steps
      if (identical(cnd$type, "update")) amounts <<- c(amounts, cnd$amount)
    })
    list(steps = steps, amounts = amounts)
  }

  sys_eq <- system_of_equations(
    "consumption ~ gdp + consumption.L(1),
    manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population + gdp,
    gdp == 0.5*manufacturing + 0.5*service",
    exogenous_variables
  )
  progress <- record_progress(
    estimates <- withr::with_seed(
      7,
      estimate(ts_data, sys_eq, dates, options = options)
    )
  )
  # 3 stochastic equations x 302 draws; how the draws are split into updates
  # depends on timing, but together they must add up to the total
  expect_equal(progress$steps, 3 * 302)
  expect_equal(sum(progress$amounts), 3 * 302)

})
