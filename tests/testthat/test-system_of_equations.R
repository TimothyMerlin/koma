test_that("system_of_equations", {
  equations <-
    "consumption ~ gdp + consumption.L(1) + consumption.L(2),
   investment ~ gdp + investment.L(1) + real_interest_rate,
   current_account ~ current_account.L(1) + world_gdp,
   manufacturing ~ manufacturing.L(1) + world_gdp,
   service ~ service.L(1) + population + gdp,
   gdp == 0.6*manufacturing + 0.4*service"
  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  result <- system_of_equations(equations, exogenous_variables)

  expect_identical(class(result), "koma_seq")
  expect_length(result, 12)

  expected_eq <-
    c(
      "consumption~constant+gdp+consumption.L(1)+consumption.L(2)",
      "investment~constant+gdp+investment.L(1)+real_interest_rate",
      "current_account~constant+current_account.L(1)+world_gdp",
      "manufacturing~constant+manufacturing.L(1)+world_gdp",
      "service~constant+service.L(1)+population+gdp",
      "gdp==0.6*manufacturing+0.4*service"
    )
  expect_identical(result$equations, expected_eq)

  expected_endogenous_variables <-
    c(
      "consumption", "investment", "current_account", "manufacturing",
      "service", "gdp"
    )
  expect_identical(
    result$endogenous_variables, expected_endogenous_variables
  )

  expect_identical(
    result$stochastic_equations,
    c(
      "consumption", "investment", "current_account", "manufacturing",
      "service"
    )
  )

  expected_identities <-
    list(gdp = list(
      equation = "gdp==0.6*manufacturing+0.4*service",
      components = list(manufacturing = "theta_gamma6_4", service = "theta_gamma6_5"),
      weights = list(theta_gamma6_4 = 0.6, theta_gamma6_5 = 0.4),
      matrix = c("gamma", "gamma")
    ))
  expect_identical(
    result$identities, expected_identities
  )

  expected_char_gamma_matrix <- structure(c(
    "1", "0", "0", "0", "0", "-gamma1_6", "0", "1", "0",
    "0", "0", "-gamma2_6", "0", "0", "1", "0", "0", "0", "0", "0",
    "0", "1", "0", "0", "0", "0", "0", "0", "1", "-gamma5_6", "0",
    "0", "0", "-theta_gamma6_4", "-theta_gamma6_5", "1"
  ), dim = c(6L, 6L), dimnames = list(
    c(
      "consumption", "investment", "current_account", "manufacturing",
      "service", "gdp"
    ), c(
      "consumption", "investment", "current_account",
      "manufacturing", "service", "gdp"
    )
  ))
  expect_identical(
    result$character_gamma_matrix,
    expected_char_gamma_matrix
  )

  expected_character_beta_matrix <- structure(c(
    "constant1", "beta1_2", "beta1_3", "0", "0", "0",
    "0", "0", "0", "0", "constant2", "0", "0", "beta2_4", "0", "0",
    "0", "beta2_8", "0", "0", "constant3", "0", "0", "0", "beta3_5",
    "0", "0", "0", "beta3_9", "0", "constant4", "0", "0", "0", "0",
    "beta4_6", "0", "0", "beta4_9", "0", "constant5", "0", "0", "0",
    "0", "0", "beta5_7", "0", "0", "beta5_10", "0", "0", "0", "0",
    "0", "0", "0", "0", "0", "0"
  ), dim = c(10L, 6L), dimnames = list(
    c(
      "constant", "consumption.L(1)", "consumption.L(2)",
      "investment.L(1)", "current_account.L(1)", "manufacturing.L(1)",
      "service.L(1)", "real_interest_rate", "world_gdp", "population"
    ), c(
      "consumption", "investment",
      "current_account", "manufacturing", "service", "gdp"
    )
  ))
  expect_identical(result$character_beta_matrix, expected_character_beta_matrix)

  expected_predet_variables <-
    c(
      "consumption.L(1)", "consumption.L(2)", "investment.L(1)",
      "current_account.L(1)", "manufacturing.L(1)", "service.L(1)"
    )
  expect_identical(result$predetermined_variables, expected_predet_variables)

  expected_tot_exo_variables <-
    c(
      "constant", "consumption.L(1)", "consumption.L(2)",
      "investment.L(1)", "current_account.L(1)", "manufacturing.L(1)",
      "service.L(1)", "real_interest_rate", "world_gdp", "population"
    )
  expect_identical(
    result$total_exogenous_variables, expected_tot_exo_variables
  )

  expect_identical(result$exogenous_variables, exogenous_variables)

  # no priors supplied
  expect_equal(result$priors, list(list(), list(), list(), list(), list(), list()))

  result
  print(result)
  format(result)
})

test_that("format.koma_seq shows the priors stored in the system", {
  equations <- "consumption ~ {0,1000}1 + {0.4,0.1}gdp + consumption.L(1:2) + {3,0.001},
gdp == 0.5*consumption + 0.5*x"
  result <- system_of_equations(equations, exogenous_variables = "x")
  out <- cli::ansi_strip(format(result))

  expect_match(
    out[1],
    "~  {0, 1000} constant + {0.4, 0.1} gdp + consumption.L(1) + consumption.L(2) + {3, 0.001}",
    fixed = TRUE
  )
  # identities have no priors and are printed as before
  expect_match(out[2], "== 0.5 * consumption + 0.5 * x", fixed = TRUE)

  # priors changed after the system was created show up in the print
  result$priors[[1]][["consumption.L(1)"]] <- list(0.9, 10)
  result$priors[[1]]$gdp <- NULL
  out <- cli::ansi_strip(format(result))
  expect_match(
    out[1],
    "~  {0, 1000} constant + gdp + {0.9, 10} consumption.L(1) + consumption.L(2) + {3, 0.001}",
    fixed = TRUE
  )
})

test_that("format.koma_seq shows the equation settings stored in the system", {
  equations <- "consumption ~ gdp + {3,0.001} [tau=1.2, ndraws=100],
service ~ gdp,
gdp == 0.5*consumption + 0.5*service"
  result <- system_of_equations(equations)
  out <- cli::ansi_strip(format(result))

  expect_match(
    out[1], "~  constant + gdp + {3, 0.001} [tau = 1.2, ndraws = 100]",
    fixed = TRUE
  )
  # equations without settings are printed as before
  expect_match(out[2], "~  constant \\+ gdp\\s*$")
  expect_match(out[3], "== 0.5 * consumption + 0.5 * service", fixed = TRUE)

  # settings changed after the system was created show up in the print
  result$equation_settings$consumption <- list()
  result$equation_settings$service <- list(tau = 0.5)
  out <- cli::ansi_strip(format(result))
  expect_match(out[1], "~  constant + gdp + {3, 0.001}", fixed = TRUE)
  expect_no_match(out[1], "[", fixed = TRUE)
  expect_match(out[2], "~  constant + gdp [tau = 0.5]", fixed = TRUE)
})

test_that("system_of_equation", {
  # returns without error when already processed equations are given as input
  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+consumption.L(2)",
    "investment~constant+gdp+investment.L(1)+real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==0.6*manufacturing+0.4*service"
  )
  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  expect_no_error(system_of_equations(equations, exogenous_variables))
})

test_that("system_of_equations stores omitted exogenous variables as character(0)", {
  result <- system_of_equations("y ~ y.L(1)")

  expect_identical(result$exogenous_variables, character(0))
  expect_identical(result$total_exogenous_variables, c("constant", "y.L(1)"))
})

test_that("system_of_equations continues a line that ends in an operator", {
  one_line <- system_of_equations(
    "a ~ b + a.L(1), b ~ b.L(1), y == 0.5*a + 0.5*b - 0.2*b.L(1)"
  )

  wrapped <- c(
    "a ~ b + a.L(1), b ~ b.L(1), y ==\n  0.5*a + 0.5*b - 0.2*b.L(1)",
    "a ~ b + a.L(1), b ~ b.L(1), y == 0.5*a +\n  0.5*b - 0.2*b.L(1)",
    "a ~ b +\n  a.L(1), b ~ b.L(1), y == 0.5*a + 0.5*b - 0.2*b.L(1)",
    "a ~\n  b + a.L(1), b ~ b.L(1), y == 0.5*a + 0.5*b - 0.2*b.L(1)",
    "a ~ b + a.L(1), b ~ b.L(1), y == 0.5*a + 0.5*b -\n  0.2*b.L(1)",
    "a ~ b + a.L(1), b ~ b.L(1), y == 0.5*\n  a + 0.5*b - 0.2*b.L(1)",
    "a ~ b + a.L(1)\nb ~ b.L(1)\ny == 0.5*a +\n  0.5*b - 0.2*b.L(1)",
    "a ~ b + a.L(1)\r\nb ~ b.L(1)\r\ny == 0.5*a +\r\n  0.5*b - 0.2*b.L(1)"
  )
  for (equations in wrapped) {
    expect_equal(system_of_equations(equations), one_line, info = equations)
  }
})

test_that("system_of_equations requires at least one equation", {
  expect_error(
    system_of_equations(),
    "No equations provided"
  )

  expect_error(
    system_of_equations(""),
    "No equations provided"
  )
})

test_that("system_of_equation throws error when exogenous not declared", {
  # Case 1
  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+consumption.L(2)",
    "investment~constant+gdp+investment.L(1)+real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==0.6*manufacturing+0.4*service"
  )
  exogenous_variables <- c("real_interest_rate", "world_gdp")

  expect_error(
    system_of_equations(equations, exogenous_variables),
    "Undeclared exogenous"
  )

  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+consumption.L(2)",
    "investment~constant+gdp+investment.L(1)+real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==0.6*manufacturing+0.4*service+inventory"
  )
  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  expect_error(
    system_of_equations(equations, exogenous_variables),
    "Undeclared exogenous"
  )
})

test_that("system_of_equation errors clearly when a variable is both a
stochastic equation and an identity", {
  # "gdp" is declared both as a stochastic equation and as an identity.
  # This is nonsensical (a variable can't simultaneously be estimated with
  # an error term and hold exactly as a deterministic combination of other
  # variables) and must be rejected before the gamma/beta matrices and
  # identities are built from it -- otherwise it produces mismatched matrix
  # dimensions and surfaces as an unrelated, low-level internal error deep in
  # identity/weight construction instead of an understandable message.
  equations <- c(
    "gdp~consumption+investment",
    "gdp==0.6*consumption+0.4*investment"
  )
  exogenous_variables <- c("consumption", "investment")

  expect_error(
    system_of_equations(equations, exogenous_variables),
    "declared as both a stochastic equation and an identity"
  )
})

test_that("validate_unique_endogenous_variables allows unique endogenous
variables", {
  expect_true(validate_unique_endogenous_variables(
    c("gdp~consumption", "consumption==0.5*investment"),
    c("gdp", "consumption")
  ))
})

test_that("validate_unique_endogenous_variables gives a specific message when
a variable is both a stochastic equation and an identity", {
  expect_error(
    validate_unique_endogenous_variables(
      c("gdp~consumption+investment", "gdp==0.6*consumption+0.4*investment"),
      c("gdp", "gdp")
    ),
    "declared as both a stochastic equation and an identity"
  )
})

test_that("validate_unique_endogenous_variables falls back to the generic
duplicate message for same-type duplicates", {
  expect_error(
    validate_unique_endogenous_variables(
      c("gdp~consumption", "gdp~investment"),
      c("gdp", "gdp")
    ),
    "Declared endogenous variables are not unique"
  )

  expect_error(
    validate_unique_endogenous_variables(
      c("gdp==0.5*consumption", "gdp==0.5*investment"),
      c("gdp", "gdp")
    ),
    "Declared endogenous variables are not unique"
  )
})

test_that("system_of_equations", {
  equations <- c(
    "consumption~gdp+consumption.L(1:2)+lag(investment, 2:3)",
    "investment~gdp+investment.L(1)+real_interest_rate",
    "current_account~current_account.L(1)+world_gdp",
    "manufacturing~manufacturing.L(1)+world_gdp",
    "service~service.L(1)+population+gdp",
    "gdp==0.6*manufacturing+0.4*service"
  )
  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  result <- system_of_equations(equations, exogenous_variables)

  expected_equations <- c(
    "consumption~constant+gdp+consumption.L(1)+consumption.L(2)+investment.L(2)+investment.L(3)",
    "investment~constant+gdp+investment.L(1)+real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==0.6*manufacturing+0.4*service"
  )

  expect_equal(result$equations, expected_equations)
})

test_that("get_variables", {
  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+42*consumption.L(2)",
    "investment~constant+gdp+investment.L(1)-real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "gdp==manufacturing+service"
  )
  result <- get_variables(equations)
  expected_result <- list(
    `consumption~constant+gdp+consumption.L(1)+42*consumption.L(2)` =
      c(
        "consumption",
        "constant", "gdp", "consumption.L(1)", "consumption.L(2)"
      ),
    `investment~constant+gdp+investment.L(1)-real_interest_rate` = c(
      "investment",
      "constant", "gdp", "investment.L(1)", "real_interest_rate"
    ),
    `current_account~constant+current_account.L(1)+world_gdp` = c(
      "current_account",
      "constant", "current_account.L(1)", "world_gdp"
    ),
    `gdp==manufacturing+service` = c(
      "gdp",
      "manufacturing", "service"
    )
  )

  expect_identical(result, expected_result)
})

test_that("system_of_equations with priors", {
  equations <-
    "consumption ~ {0,1000}1 + {0.4,0.1}gdp + {0.1,0.2}service +{0.9,10}consumption.L(1) + {0, 1000}consumption.L(2) + {3,0.001},
   investment ~ gdp + investment.L(1) + real_interest_rate,
   current_account ~ current_account.L(1) + world_gdp,
   manufacturing ~ manufacturing.L(1) + world_gdp,
   service ~ service.L(1) + population + gdp,
   gdp == 0.6*manufacturing + 0.4*service"

  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  result <- system_of_equations(equations, exogenous_variables)

  expected_priors <- list(
    list(
      constant = list(0, 1000),
      gdp = list(0.4, 0.1),
      service = list(0.1, 0.2),
      "consumption.L(1)" = list(0.9, 10),
      "consumption.L(2)" = list(0, 1000),
      epsilon = list(3, 0.001)
    ), list(), list(), list(), list(), list()
  )

  expect_equal(result$priors, expected_priors)
})

test_that("system_of_equations with no gamma parameters", {
  equations <-
    "manufacturing ~ manufacturing.L(1) + world_gdp,
    service ~ service.L(1) + population"
  exogenous_variables <- c("world_gdp", "population")

  sys_eq <- system_of_equations(equations, exogenous_variables)

  expected_stochastic_equations <- c("manufacturing", "service")
  expect_equal(sys_eq$stochastic_equations, expected_stochastic_equations)
})


test_that("system_of_equations, AR(1) model", {
  # Case: AR(1) model
  equations <- "manufacturing ~ manufacturing.L(1) - 1"
  exogenous_variables <- c()

  sys_eq <- system_of_equations(equations, exogenous_variables)

  expected_character_beta_matrix <- structure(
    c("0", "beta1_2"),
    dim = 2:1,
    dimnames = list(c("constant", "manufacturing.L(1)"), "manufacturing")
  )

  expected_character_gamma_matrix <- structure(
    1,
    dim = c(1L, 1L),
    dimnames = list("manufacturing", "manufacturing")
  )

  expect_identical(sys_eq$character_beta_matrix, expected_character_beta_matrix)
  expect_identical(sys_eq$character_gamma_matrix, expected_character_gamma_matrix)
})

test_that("system_of_equations, with equation specific settings", {
  equations <- c(
    "consumption~gdp+consumption.L(1:2)+lag(investment, 2:3),
    investment~gdp+investment.L(1)+real_interest_rate [tau = 0.1, ndraws = 100],
    current_account~current_account.L(1)+world_gdp,
    manufacturing~manufacturing.L(1)+world_gdp,
    service~service.L(1)+population+gdp,
    gdp==0.6*manufacturing+0.4*service"
  )
  exogenous_variables <- c("real_interest_rate", "world_gdp", "population")

  result <- system_of_equations(equations, exogenous_variables)

  expected_equation_settings <- list(
    consumption = list(),
    investment = list(tau = 0.1, ndraws = 100),
    current_account = list(),
    manufacturing = list(),
    service = list(),
    gdp = list()
  )

  expect_equal(result$equation_settings, expected_equation_settings)
})

test_that("system_of_equations warns on unknown equation settings", {
  # unsupported option
  equations <- "consumption ~ gdp + consumption.L(1) [dates = list(estimation = list(start = c(1980, 1)))],
    gdp == 1*consumption"
  expect_warning(
    system_of_equations(equations, character()),
    "dates.*consumption"
  )

  # typo of a known option
  equations <- "investment ~ gdp + investment.L(1) [ndraw = 100, tau = 1.2],
    gdp == 1*investment"
  expect_warning(
    system_of_equations(equations, character()),
    "ndraw.*investment"
  )
})

test_that("system_of_equations, known equation settings do not warn", {
  equations <- "consumption ~ gdp + consumption.L(1) [ndraws = 100, burnin_ratio = 0.3, nstore = 2, tau = 1.2, acceptance_prob = c(0.2, 0.7)],
    gdp == 1*consumption"

  expect_no_warning(system_of_equations(equations, character()))
})

test_that("parse_equation, with intercept", {
  expected_result <- "consumption~constant+gdp+consumption.L(1)+consumption.L(2)"

  # implicit intercept
  equation <- "consumption~gdp+consumption.L(1)+consumption.L(2)"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)

  # explicit intercept (1)
  equation <- "consumption~gdp+consumption.L(1)+1+consumption.L(2)"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)

  # explicit intercept (constant)
  equation <- "consumption~gdp+consumption.L(1)+constant+consumption.L(2)"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)

  # explicit leading intercept
  equation <- "consumption~1+gdp+consumption.L(1)+consumption.L(2)"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)

  # explicit trailing intercept
  equation <- "consumption~gdp+consumption.L(1)+consumption.L(2)+1"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)
})

test_that("parse_equation, with interept and priors", {
  expected_result <- "consumption~constant+gdp+consumption.L(1)+consumption.L(2)"

  equation <- "consumption~{0,1}1+{1,0.1}gdp+consumption.L(1)+consumption.L(2)+{3,0.001}"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)
})

test_that("parse_equation, without intercept", {
  expected_result <- "consumption~gdp+consumption.L(1)+consumption.L(2)"

  # without intercept, 0
  equation <- "consumption~gdp+0+consumption.L(1)+consumption.L(2)"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)

  # leading, without intercept, 0
  equation <- "consumption~0+gdp+consumption.L(1)+consumption.L(2)"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)

  # trailing, without intercept, 0
  equation <- "consumption~gdp+consumption.L(1)+consumption.L(2)+0"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)

  # without intercept, -1
  equation <- "consumption~gdp-1+consumption.L(1)+consumption.L(2)"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)

  # leading, without intercept, -1
  equation <- "consumption~-1+gdp+consumption.L(1)+consumption.L(2)"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)

  # trailing, without intercept, -1
  equation <- "consumption~gdp+consumption.L(1)+consumption.L(2)-1"
  result <- parse_equation(equation)
  expect_equal(result, expected_result)
})

test_that("parse_lags", {
  equations <- c(
    "consumption~constant+gdp+consumption.L(1:2)",
    "investment~constant+gdp+lag(investment,1:2)+real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturingL1+world_gdp",
    "service~constant+lag(service,1)+population+gdp",
    "gdp==0.5*manufacturing+0.5*service"
  )
  out <- parse_lags(equations)

  expected_variables <- c(
    "consumption.L(1)",
    "consumption.L(2)",
    "current_account.L(1)",
    "investment.L(1)",
    "investment.L(2)",
    "service.L(1)"
  )
  expected_equations <- c(
    "consumption~constant+gdp+consumption.L(1)+consumption.L(2)",
    "investment~constant+gdp+investment.L(1)+investment.L(2)+real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturingL1+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==0.5*manufacturing+0.5*service"
  )

  expect_equal(out$variables, expected_variables)
  expect_equal(out$equations, expected_equations)
})

test_that("parse_lags", {
  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+consumption.L(2)",
    "investment~constant+gdp+investment.L(1)+real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp", "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp", "gdp==0.6*manufacturing+0.4*service"
  )

  out <- parse_lags(equations)

  expected_variables <- c(
    "consumption.L(1)",
    "consumption.L(2)",
    "investment.L(1)",
    "current_account.L(1)",
    "manufacturing.L(1)",
    "service.L(1)"
  )
  expected_equations <- c(
    "consumption~constant+gdp+consumption.L(1)+consumption.L(2)",
    "investment~constant+gdp+investment.L(1)+real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==0.6*manufacturing+0.4*service"
  )

  expect_equal(out$variables, expected_variables)
  expect_equal(out$equations, expected_equations)
})

test_that("extract_priors", {
  equation <- "consumption~{.1,1000}1+{-.4,.1}gdp+{.9,10}consumption.L(1)+{0,1000}consumption.L(2)+{4,.002}"

  result <- extract_priors(equation)

  expected_result <- list(
    constant = list(0.1, 1000),
    gdp = list(-0.4, 0.1),
    "consumption.L(1)" = list(0.9, 10),
    "consumption.L(2)" = list(0, 1000),
    epsilon = list(4, 0.002)
  )

  expect_equal(result, expected_result)
})

test_that("extract_priors, removes invalid priors", {
  expected_result <- list(
    gdp = list(0.4, 0.1),
    "consumption.L(1)" = list(0.9, 10),
    "consumption.L(2)" = list(0, 1000)
  )

  # invalid prior for 0
  equation <- "consumption~{.1,1000}0+{.4,.1}gdp+{.9,10}consumption.L(1)+{0,1000}consumption.L(2)+{4,.002}"
  expect_warning(extract_priors(equation))
  suppressWarnings(
    result <- extract_priors(equation)
  )
  expect_equal(result, expected_result)

  # error term prior not at end
  equation <- "consumption~{.4,.1}gdp+{.9,10}consumption.L(1)+{4,.002}+{0,1000}consumption.L(2)"
  expect_warning(extract_priors(equation))
  suppressWarnings(
    result <- extract_priors(equation)
  )
  expect_equal(result, expected_result)
})

test_that("extract_priors works when no priors supplied", {
  equation <- "consumption~gdp+consumption.L(1)+consumption.L(2)"

  result <- extract_priors(equation)
  expected_result <- list()
  expect_equal(result, expected_result)
})

test_that("extract_priors applies a prior to every lag in .L() shorthand", {
  # comma-separated lags
  result <- extract_priors("y~{0,1000}x.L(1,3,5)")
  expect_equal(result, list(
    "x.L(1)" = list(0, 1000),
    "x.L(3)" = list(0, 1000),
    "x.L(5)" = list(0, 1000)
  ))

  # range
  result <- extract_priors("y~{0.5,2}x.L(1:3)")
  expect_equal(result, list(
    "x.L(1)" = list(0.5, 2),
    "x.L(2)" = list(0.5, 2),
    "x.L(3)" = list(0.5, 2)
  ))

  # mixed range and single lags
  result <- extract_priors("y~{0.5,2}x.L(1:2,4)")
  expect_equal(result, list(
    "x.L(1)" = list(0.5, 2),
    "x.L(2)" = list(0.5, 2),
    "x.L(4)" = list(0.5, 2)
  ))
})

test_that("extract_priors applies a prior to every lag in lag() shorthand", {
  result <- extract_priors("y~{0,1000}lag(x,1,3)")
  expect_equal(result, list(
    "x.L(1)" = list(0, 1000),
    "x.L(3)" = list(0, 1000)
  ))

  result <- extract_priors("y~{0,1000}lag(x,1:2)")
  expect_equal(result, list(
    "x.L(1)" = list(0, 1000),
    "x.L(2)" = list(0, 1000)
  ))
})

test_that("extract_priors does not leak lag shorthand priors to the unlagged variable", {
  result <- extract_priors("y~{0.2,0.1}x+{0,1000}x.L(1,2)")
  expect_equal(result, list(
    x = list(0.2, 0.1),
    "x.L(1)" = list(0, 1000),
    "x.L(2)" = list(0, 1000)
  ))
})

test_that("extract_priors keeps order and error term with lag shorthand", {
  equation <- "y~{.1,1000}1+{0,1000}y.L(1:2)+{.3,.1}x+{4,.002}"
  result <- extract_priors(equation)
  expect_equal(result, list(
    constant = list(0.1, 1000),
    "y.L(1)" = list(0, 1000),
    "y.L(2)" = list(0, 1000),
    x = list(0.3, 0.1),
    epsilon = list(4, 0.002)
  ))
})

test_that("lag shorthand priors reach every lagged coefficient in construct_priors_j", {
  equations <- "consumption ~ {0.2,0.1}gdp + {0.9,10}consumption.L(1,3),
  gdp == consumption + investment"
  sys_eq <- system_of_equations(equations, c("investment"))

  priors_j <- construct_priors_j(
    sys_eq$priors, sys_eq$character_gamma_matrix,
    sys_eq$character_beta_matrix, 1
  )

  beta_rows <- rownames(sys_eq$character_beta_matrix)
  for (lagged in c("consumption.L(1)", "consumption.L(3)")) {
    pos <- which(beta_rows == lagged)
    expect_equal(priors_j$theta_mean[pos], 0.9, label = lagged)
    expect_equal(priors_j$theta_vcv[pos, pos], 10, label = lagged)
  }
  # the endogenous gdp prior is untouched by the lag shorthand
  expect_equal(priors_j$gamma_mean[1], 0.2)
  expect_equal(priors_j$gamma_vcv[1, 1], 0.1)
})

test_that("get_endogenous_variables returns the correct endogenous variables", {
  # Test case 1
  equations_1 <- c("x == y", "y == z")
  expected_1 <- c("x", "y")
  result_1 <- get_endogenous_variables(equations_1)
  expect_equal(result_1, expected_1)

  # Test case 2: Identity equation present
  equations_2 <- c(
    "(nom_x)*x == (nom_a)*a + (nom_b)*b",
    "y == 1*c - 1*d",
    "z == e * f"
  )
  expected_2 <- c("x", "y", "z")
  result_2 <- get_endogenous_variables(equations_2)
  expect_equal(result_2, expected_2)
})

test_that("extract_endogenous_variables returns the correct endogenous variables", {
  # --- Test case 1: Simple identity equations ---
  equations_1 <- c(
    "x == y",
    "y == z"
  )
  expected_1 <- c("x", "y")
  result_1 <- extract_endogenous_variables(equations_1)
  expect_equal(result_1, expected_1)

  # --- Test case 2: Identity with weights and injected parameters ---
  equations_2 <- c(
    "(nom_x)*x == (nom_a)*a + (nom_b)*b",
    "y == 1*c - 1*d",
    "z == e * f" # stochastic-looking but still identity
  )
  expected_2 <- c("x", "y", "z")
  result_2 <- extract_endogenous_variables(equations_2)
  expect_equal(result_2, expected_2)

  # --- Test case 3: New stochastic notation with ~ and new lag syntax ---
  equations_3 <- c(
    "consumption ~ constant + gdp + consumption.L(1)",
    "investment ~ constant + gdp + investment.L(1) + real_interest_rate"
  )
  expected_3 <- c("consumption", "investment")
  result_3 <- extract_endogenous_variables(equations_3)
  expect_equal(result_3, expected_3)

  # --- Test case 4: Mixed system with identity and stochastic ---
  equations_4 <- c(
    "gdp == (alpha)*consumption + (1 - alpha)*investment",
    "consumption ~ constant + gdp + consumption.L(1)"
  )
  expected_4 <- c("gdp", "consumption")
  result_4 <- extract_endogenous_variables(equations_4)
  expect_equal(result_4, expected_4)

  # --- Test case 5: Mixed system with stochastic, identity, and injected params ---
  equations_5 <- c(
    "inflation ~ constant + output_gap + inflation.L(1)",
    "output_gap ~ constant + real_interest_rate",
    "nominal_gdp == (price_level) * real_gdp"
  )
  expected_5 <- c("inflation", "output_gap", "nominal_gdp")
  result_5 <- extract_endogenous_variables(equations_5)
  expect_equal(result_5, expected_5)

  # --- Test case 6: Redundant definitions (should return unique vars) ---
  equations_6 <- c(
    "x ~ y + z",
    "x == (param)*a + (1-param)*b"
  )
  expected_6 <- c("x")
  result_6 <- extract_endogenous_variables(equations_6)
  expect_equal(result_6, expected_6)

  # --- Test case 7: Complex identities with multi-level weights ---
  equations_7 <- c(
    "(nom_x)*x == (param1)*(a + b) + (param2)*c",
    "y == (lambda) * z + (1 - lambda) * t"
  )
  expected_7 <- c("x", "y")
  result_7 <- extract_endogenous_variables(equations_7)
  expect_equal(result_7, expected_7)
})

test_that("get_identities", {
  equations <- c(
    "consumption~gdp+consumption.L(1)+consumption.L(2)",
    "investment~gdp+investment.L(1)+real_interest_rate",
    "current_account~current_account.L(1)+world_gdp",
    "manufacturing~manufacturing.L(1)+world_gdp",
    "service~service.L(1)+population+gdp",
    "gdp==(nom_manufacturing/nom_gdp)*manufacturing+(nom_service/nom_gdp)*service+1*current_account.L(1)",
    "real_interest_rate==1*nominal_interest_rate-1*inflation_rate"
  )
  exogenous_variables <- c("nominal_interest_rate", "inflation_rate", "population", "world_gdp")

  character_gamma_matrix <-
    structure(c(
      "1", "0", "0", "0", "0", "-gamma1_6", "0", "0", "1",
      "0", "0", "0", "-gamma2_6", "-gamma2_7", "0", "0", "1", "0",
      "0", "0", "0", "0", "0", "0", "1", "0", "0", "0", "0", "0", "0",
      "0", "1", "-gamma5_6", "0", "0", "0", "0", "-theta6_4",
      "-theta6_5", "1", "0", "0", "0", "0", "0", "0", "0", "1"
    ), dim = c(7L, 7L), dimnames = list(c(
      "consumption", "investment", "current_account",
      "manufacturing", "service", "gdp", "real_interest_rate"
    ), c(
      "consumption",
      "investment", "current_account", "manufacturing", "service",
      "gdp", "real_interest_rate"
    )))

  character_beta_matrix <-
    structure(c(
      "constant1", "beta1_2", "beta1_3", "0", "0", "0",
      "0", "0", "0", "0", "0", "constant2", "0", "0", "beta2_4", "0",
      "0", "0", "0", "0", "0", "0", "constant3", "0", "0", "0", "beta3_5",
      "0", "0", "0", "0", "0", "beta3_11", "constant4", "0", "0", "0",
      "0", "beta4_6", "0", "0", "0", "0", "beta4_11", "constant5",
      "0", "0", "0", "0", "0", "beta5_7", "0", "0", "beta5_10", "0",
      "0", "0", "0", "0", "theta6_5", "0", "0", "0", "0", "0", "0",
      "0", "0", "0", "0", "0", "0", "0", "theta7_8", "theta7_9", "0",
      "0"
    ), dim = c(11L, 7L), dimnames = list(c(
      "constant", "consumption.L(1)",
      "consumption.L(2)", "investment.L(1)", "current_account.L(1)",
      "manufacturing.L(1)", "service.L(1)", "nominal_interest_rate",
      "inflation_rate", "population", "world_gdp"
    ), c(
      "consumption",
      "investment", "current_account", "manufacturing", "service",
      "gdp", "real_interest_rate"
    )))

  result <- get_identities(
    equations, character_gamma_matrix, character_beta_matrix
  )

  expected_identities <- list(
    gdp = list(
      equation = "gdp==(nom_manufacturing/nom_gdp)*manufacturing+(nom_service/nom_gdp)*service+1*current_account.L(1)",
      components = list(
        manufacturing = "theta6_4",
        service = "theta6_5",
        `current_account.L(1)` = "theta6_5"
      ),
      weights = list(
        theta6_4 = "nom_manufacturing/nom_gdp",
        theta6_5 = "nom_service/nom_gdp",
        theta6_5 = 1
      ),
      matrix = c("gamma", "gamma", "beta")
    ),
    real_interest_rate = list(
      equation =
        "real_interest_rate==1*nominal_interest_rate-1*inflation_rate",
      components = list(
        nominal_interest_rate = "theta7_8", inflation_rate = "theta7_9"
      ),
      weights = list(
        theta7_8 = 1,
        theta7_9 = -1
      ),
      matrix = c("beta", "beta")
    )
  )

  expect_identical(result, expected_identities)
})

test_that("get_identities with lags", {
  equations <- c(
    "consumption~gdp+consumption.L(1)+disposable_income_level.L(1)+consumption_level.L(1)",
    "investment~gdp+investment.L(1)+real_interest_rate",
    "current_account~current_account.L(1)+world_gdp",
    "manufacturing~manufacturing.L(1)+world_gdp",
    "service~service.L(1)+population+gdp",
    "gdp==0.6*manufacturing+0.4*service",
    "disposable_income_level==1*disposable_income+1*disposable_income_level.L(1)",
    "consumption_level==1*consumption+1*consumption_level.L(1)"
  )

  character_beta_matrix <- structure(c(
    "constant1", "beta1_2", "beta1_3", "beta1_4", "0",
    "0", "0", "0", "0", "0", "0", "0", "constant2", "0", "0", "0",
    "beta2_5", "0", "0", "0", "beta2_9", "0", "0", "0", "constant3",
    "0", "0", "0", "0", "beta3_6", "0", "0", "0", "beta3_10", "0",
    "0", "constant4", "0", "0", "0", "0", "0", "beta4_7", "0", "0",
    "beta4_10", "0", "0", "constant5", "0", "0", "0", "0", "0", "0",
    "beta5_8", "0", "0", "beta5_11", "0", "0", "0", "0", "0", "0",
    "0", "0", "0", "0", "0", "0", "0", "0", "0", "theta7_3", "0",
    "0", "0", "0", "0", "0", "0", "0", "theta7_12", "0", "0", "0",
    "theta8_4", "0", "0", "0", "0", "0", "0", "0", "0"
  ), dim = c(12L, 8L), dimnames = list(c(
    "constant", "consumption.L(1)", "disposable_income_level.L(1)",
    "consumption_level.L(1)", "investment.L(1)", "current_account.L(1)",
    "manufacturing.L(1)", "service.L(1)", "real_interest_rate", "world_gdp",
    "population", "disposable_income"
  ), c(
    "consumption", "investment", "current_account",
    "manufacturing", "service", "gdp", "disposable_income_level",
    "consumption_level"
  )))

  character_gamma_matrix <- structure(c(
    "1", "0", "0", "0", "0", "-gamma1_6", "0", "0", "0",
    "1", "0", "0", "0", "-gamma2_6", "0", "0", "0", "0", "1", "0",
    "0", "0", "0", "0", "0", "0", "0", "1", "0", "0", "0", "0", "0",
    "0", "0", "0", "1", "-gamma5_6", "0", "0", "0", "0", "0", "-theta6_4",
    "-theta6_5", "1", "0", "0", "0", "0", "0", "0", "0", "0", "1",
    "0", "-theta8_1", "0", "0", "0", "0", "0", "0", "1"
  ), dim = c(8L, 8L), dimnames = list(c(
    "consumption", "investment", "current_account",
    "manufacturing", "service", "gdp", "disposable_income_level",
    "consumption_level"
  ), c(
    "consumption", "investment", "current_account",
    "manufacturing", "service", "gdp", "disposable_income_level",
    "consumption_level"
  )))

  result <- get_identities(
    equations, character_gamma_matrix, character_beta_matrix
  )

  expected_identities <- list(
    gdp = list(
      equation = "gdp==0.6*manufacturing+0.4*service",
      components = list(manufacturing = "theta6_4", service = "theta6_5"),
      weights = list(theta6_4 = 0.6, theta6_5 = 0.4),
      matrix = c("gamma", "gamma")
    ),
    disposable_income_level = list(
      equation = "disposable_income_level==1*disposable_income+1*disposable_income_level.L(1)",
      components = list(
        disposable_income = "theta7_12",
        "disposable_income_level.L(1)" = "theta7_3"
      ),
      weights = list(theta7_12 = 1, theta7_3 = 1),
      matrix = c("beta", "beta")
    ),
    consumption_level = list(
      equation = "consumption_level==1*consumption+1*consumption_level.L(1)",
      components = list(
        consumption = "theta8_1",
        "consumption_level.L(1)" = "theta8_4"
      ),
      weights = list(theta8_1 = 1, theta8_4 = 1),
      matrix = c("gamma", "beta")
    )
  )

  expect_identical(result, expected_identities)
})

test_that("get_weights", {
  eq <- "gdp==(nom_manufacturing/nom_gdp)*manufacturing+(nom_service/nom_gdp)*service"
  result <- get_weights(eq)

  expected_result <- list(gdp = list(
    equation = "gdp==(nom_manufacturing/nom_gdp)*manufacturing+(nom_service/nom_gdp)*service",
    components = list(manufacturing = NULL, service = NULL),
    weights = list("nom_manufacturing/nom_gdp", "nom_service/nom_gdp")
  ))

  expect_equal(result, expected_result)
})

test_that("get_weights", {
  eq <- c(
    "gdp==(0.3)*manufacturing+(nom_service/nom_gdp)*service"
  )
  result <- get_weights(eq)

  expected_result <- list(gdp = list(
    equation = "gdp==(0.3)*manufacturing+(nom_service/nom_gdp)*service",
    components = list(manufacturing = NULL, service = NULL),
    weights = list(0.3, "nom_service/nom_gdp")
  ))

  expect_equal(result, expected_result)
})

test_that("get_weights", {
  eq <- c(
    "gdp==0.3*manufacturing+(nom_service/nom_gdp)*service"
  )
  result <- get_weights(eq)

  expected_result <- list(gdp = list(
    equation = "gdp==0.3*manufacturing+(nom_service/nom_gdp)*service",
    components = list(manufacturing = NULL, service = NULL),
    weights = list(0.3, "nom_service/nom_gdp")
  ))

  expect_equal(result, expected_result)
})

test_that("get_weights", {
  eq <- c(
    "real_interest_rate==1*nominal_interest_rate-1*inflation_rate"
  )
  result <- get_weights(eq)

  expected_result <- list(real_interest_rate = list(
    equation = "real_interest_rate==1*nominal_interest_rate-1*inflation_rate",
    components = list(nominal_interest_rate = NULL, inflation_rate = NULL),
    weights = list(1, -1)
  ))

  expect_equal(result, expected_result)
})

test_that("get_weights with lags", {
  eq <- c(
    "x==1*y-1*x.L(1)"
  )
  result <- get_weights(eq)

  expected_result <- list(x = list(
    equation = "x==1*y-1*x.L(1)",
    components = list(y = NULL, "x.L(1)" = NULL),
    weights = list(1, -1)
  ))

  expect_equal(result, expected_result)
})

test_that("get_weights separates a variable from its own lag", {
  weights <- function(eq) unname(get_weights(eq)$gdp$weights)

  expect_equal(weights("gdp==1*m-1*m.L(1)"), list(1, -1))
  expect_equal(weights("gdp==0.5*m.L(1)+0.5*m"), list(0.5, 0.5))
  expect_equal(weights("gdp==(nom_m/nom_gdp)*m-0.2*m.L(2)"), list("nom_m/nom_gdp", -0.2))
})

test_that("get_weights uses 1 for components without a weight", {
  weights <- function(eq) unname(get_weights(eq)$gdp$weights)

  expect_equal(weights("gdp==m+s"), list(1, 1))
  expect_equal(weights("gdp==m-s"), list(1, -1))
  expect_equal(weights("gdp==-m+0.5*s"), list(-1, 0.5))
  expect_equal(weights("gdp==m-m.L(1)"), list(1, -1))
  expect_equal(weights("gdp==m.L(1)+(nom_s/nom_gdp)*s"), list(1, "nom_s/nom_gdp"))
})

test_that("identities with own lags and without weights can be estimated", {
  skip_on_cran()
  dates <- list(
    estimation = list(start = c(1977, 1), end = c(2019, 4)),
    forecast = list(start = c(2023, 2), end = c(2024, 1))
  )
  sys_eq <- system_of_equations(
    "manufacturing ~ world_gdp + manufacturing.L(1),
    service ~ population + service.L(1),
    gdp == manufacturing - manufacturing.L(1) + service",
    c("world_gdp", "population")
  )
  expect_equal(unname(sys_eq$identities$gdp$weights), list(1, -1, 1))

  ts_data <- simulated_data$ts_data
  ts_data[sys_eq$endogenous_variables] <- lapply(
    sys_eq$endogenous_variables,
    function(x) stats::window(ts_data[[x]], end = c(2023, 1))
  )
  est <- withr::with_seed(7, estimate(
    ts_data, sys_eq, dates,
    options = list(gibbs = list(ndraws = 50))
  ))
  out <- forecast(est, dates, options = list(approximate = TRUE))
  manufacturing <- as.numeric(out$mean$manufacturing)
  last <- as.numeric(stats::window(
    rate(simulated_data$ts_data$manufacturing),
    start = c(2023, 1), end = c(2023, 1)
  ))
  expect_equal(
    as.numeric(out$mean$gdp),
    manufacturing - c(last, manufacturing[-4]) + as.numeric(out$mean$service)
  )
})

test_that("get_weight_variables", {
  equations <- c(
    "gdp==0.3*manufacturing+(nom_service/nom_gdp)*service",
    "gdp==(nom_manufacturing*3)*manufacturing+(-3.8+.1)*service"
  )
  result <- get_weight_variables(equations)

  expected_result <- c("nom_gdp", "nom_manufacturing", "nom_service")

  expect_equal(result, expected_result)
  expect_identical(get_weight_variables("gdp==0.3*manufacturing"), character(0))
})

test_that("system_of_equations names an invalid weight expression", {
  expect_error(
    system_of_equations("a ~ a.L(1), b ~ b.L(1), y == (n_a/)*a + (n_b/n_y)*b"),
    "Invalid weight .*n_a/.* in equation .*y==",
    class = "rlang_error"
  )
})

test_that("parse_lags", {
  equations <- c(
    "a~y+x.L(10:12)+lag(x, 2:3)",
    "b~lag(y,2:4)"
  )

  out <- parse_lags(equations)

  expected_vars <- c(
    "x.L(10)", "x.L(11)", "x.L(12)", "x.L(2)", "x.L(3)",
    "y.L(2)", "y.L(3)", "y.L(4)"
  )
  expect_equal(sort(out$variables), sort(expected_vars))

  expected_equations <- c(
    "a~y+x.L(10)+x.L(11)+x.L(12)+x.L(2)+x.L(3)",
    "b~y.L(2)+y.L(3)+y.L(4)"
  )
  expect_equal(out$equations, expected_equations)
})
test_that("extract_lagged_vars returns the correct lagged variables", {
  # Define patterns for L() and lag()
  # var_pos captures the group that contains the variable name
  # lag_spec_pos captures the group that contains the lag specification
  patterns <- list(
    list(
      regex = "([a-zA-Z0-9_]+)\\.L\\(([^\\)]+)\\)",
      var_pos = 1, lag_spec_pos = 2
    ),
    list(
      regex = "lag\\(([a-zA-Z0-9_\\.]+),\\s*([^)]+)\\)",
      var_pos = 1, lag_spec_pos = 2
    )
  )

  # --- Test case: Simple lags in new syntax ---
  equations <- c(
    "w==a+b",
    "x~x.L(1)",
    "y~y.L(1)+x.L(2)",
    "z~z.L(2)+c.L(1)"
  )
  expected <- c("c.L(1)", "x.L(1)", "x.L(2)", "y.L(1)", "z.L(2)")

  result <- extract_lagged_vars(equations, patterns[[1]])
  expect_equal(sort(result$variables), sort(expected))

  # --- Test case: lag() function notation ---
  equations <- c(
    "x ~ lag(x, 1)",
    "y ~ lag(y, 1) + lag(x, 1)"
  )
  expected <- c("x.L(1)", "y.L(1)")
  result <- extract_lagged_vars(equations, patterns[[2]])
  expect_equal(sort(result$variables), sort(expected))

  # --- Test case: Variables with numbers and lags ---
  equations <- c(
    "x1 ~ x1.L(3)",
    "y2 ~ lag(y2, 1) + lag(x, 1)"
  )
  expected <- c("x.L(1)", "y2.L(1)")
  result <- extract_lagged_vars(equations, patterns[[2]])
  expect_equal(sort(result$variables), sort(expected))

  # --- Test case: Lag ranges x.L(1:3) and lag(x, 2:4) ---
  equations <- c(
    "a ~ y + x.L(10:12) + lag(x, 2:3)",
    "b ~ lag(y, 2:4)"
  )
  expected <- c(
    "x.L(10)", "x.L(11)", "x.L(12)", "x.L(2)", "x.L(3)", "y.L(2)",
    "y.L(3)", "y.L(4)"
  )
  result <- c(
    extract_lagged_vars(equations, patterns[[1]])[["variables"]],
    extract_lagged_vars(equations, patterns[[2]])[["variables"]]
  )
  expect_equal(sort(result), sort(expected))

  # --- Test case: Mixed notation in same equation ---
  equations <- c("c ~ x.L(1) + lag(x, 2) + x.L(3:4) + lag(y, 1:2)")
  expected <- c("x.L(1)", "x.L(2)", "x.L(3)", "x.L(4)", "y.L(1)", "y.L(2)")
  result <- c(
    extract_lagged_vars(equations, patterns[[1]])[["variables"]],
    extract_lagged_vars(equations, patterns[[2]])[["variables"]]
  )
  expect_equal(sort(result), sort(expected))

  # --- Test case: Multiple lags and ranges in x.L() and lag() ---
  equations <- c("u ~ x.L(1:3, 5) + lag(y, 2:4, 6)")
  expected <- c(
    "x.L(1)", "x.L(2)", "x.L(3)", "x.L(5)",
    "y.L(2)", "y.L(3)", "y.L(4)", "y.L(6)"
  )
  result <- c(
    extract_lagged_vars(equations, patterns[[1]])[["variables"]],
    extract_lagged_vars(equations, patterns[[2]])[["variables"]]
  )
  expect_equal(sort(result), sort(expected))
})

test_that("expand_dummies expands a range spec", {
  equation <- "consp~ydispbr+consp.L(1)+dummies(covid,1:8)"
  expected <- paste0(
    "consp~ydispbr+consp.L(1)+",
    paste(paste0("covid_", 1:8), collapse = "+")
  )
  expect_equal(expand_dummies(equation), expected)
})

test_that("expand_dummies expands a range + list spec", {
  equation <- "y~x1+dummies(season,1:3,5)"
  expect_equal(expand_dummies(equation), "y~x1+season_1+season_2+season_3+season_5")
})

test_that("expand_dummies handles a dummies() call at the start, middle, and
end of the RHS", {
  expect_equal(expand_dummies("y~dummies(covid,1:2)+x1"), "y~covid_1+covid_2+x1")
  expect_equal(expand_dummies("y~x1+dummies(covid,1:2)+x2"), "y~x1+covid_1+covid_2+x2")
  expect_equal(expand_dummies("y~x1+dummies(covid,1:2)"), "y~x1+covid_1+covid_2")
})

test_that("expand_dummies expands multiple dummies() calls in one equation", {
  equation <- "y~x1+dummies(covid,1:2)+dummies(season,1:2)"
  expect_equal(expand_dummies(equation), "y~x1+covid_1+covid_2+season_1+season_2")
})

test_that("expand_dummies leaves equations without dummies() unchanged", {
  equation <- "y~x1+x2"
  expect_equal(expand_dummies(equation), equation)
})

test_that("expand_dummies throws a clear error for an empty spec", {
  expect_error(expand_dummies("y~x1+dummies(covid,)"), "Invalid.*dummies")
})

test_that("expand_dummies throws a clear error for a non-numeric spec", {
  expect_error(expand_dummies("y~x1+dummies(covid,abc)"), "Invalid.*dummies")
})

test_that("expand_dummies throws a clear error for an invalid prefix", {
  expect_error(expand_dummies("y~x1+dummies(1covid,1:8)"), "Invalid.*dummies")
})

test_that("expand_lhs_weight divides every right-hand weight by the
aggregate's weight", {
  expect_equal(
    expand_lhs_weight("(nx)*x==(na)*a+(nb)*b"),
    "x==(na/nx)*a+(nb/nx)*b"
  )
  expect_equal(
    expand_lhs_weight("(nx)*x==(na)*a-(nb)*b.L(1)"),
    "x==(na/nx)*a-(nb/nx)*b.L(1)"
  )
  expect_equal(
    expand_lhs_weight("(nx)*x==(na/pa)*a+(-nb)*b"),
    "x==(na/pa/nx)*a+(-nb/nx)*b"
  )
})

test_that("expand_lhs_weight leaves other equations unchanged", {
  equations <- c("y~x1+x2", "x==(na/nx)*a+(nb/nx)*b", "d==a-a.L(1)")
  expect_equal(expand_lhs_weight(equations), equations)
})

test_that("expand_lhs_weight requires a single variable as aggregate weight", {
  expect_error(
    expand_lhs_weight("(nx/px)*x==(na)*a+(nb)*b"),
    "Invalid.*weight"
  )
  expect_error(
    expand_lhs_weight("(0.5)*x==(na)*a+(nb)*b"),
    "Invalid.*weight"
  )
})

test_that("expand_lhs_weight requires a variable weight on every
right-hand term", {
  # unweighted term
  expect_error(
    expand_lhs_weight("(nx)*x==(na)*a+b"),
    "Invalid.*weight"
  )
  # numeric weight
  expect_error(
    expand_lhs_weight("(nx)*x==(na)*a+(0.5)*b"),
    "Invalid.*weight"
  )
  # compound weight that cannot be divided without nested parentheses
  expect_error(
    expand_lhs_weight("(nx)*x==(na+nc)*a+(nb)*b"),
    "Invalid.*weight"
  )
})

test_that("system_of_equations treats a weight on the left-hand side of an
identity like dividing every right-hand weight by it", {
  stochastic <- c("a~a.L(1)", "b~b.L(1)")
  short <- system_of_equations(
    c(stochastic, "(nx) * x == (na) * a + (nb) * b"),
    character()
  )
  long <- system_of_equations(
    c(stochastic, "x == (na/nx) * a + (nb/nx) * b"),
    character()
  )

  expect_equal(short, long)
  expect_equal(short$weight_variables, c("na", "nb", "nx"))
})

test_that("system_of_equations expands dummies() and requires the expanded
names to be declared as exogenous", {
  equation <- "consp~ydispbr+consp.L(1)+dummies(covid,1:8)"
  exogenous_variables <- c("ydispbr", paste0("covid_", 1:8))

  result <- system_of_equations(equation, exogenous_variables)

  expected_eq <- paste0(
    "consp~constant+ydispbr+consp.L(1)+",
    paste(paste0("covid_", 1:8), collapse = "+")
  )
  expect_equal(result$equations, expected_eq)
})

test_that("system_of_equations does not auto-register dummies() variables:
a missing declaration still errors", {
  equation <- "consp~ydispbr+dummies(covid,1:8)"
  # covid_5 deliberately left out
  exogenous_variables <- c("ydispbr", paste0("covid_", c(1:4, 6:8)))

  expect_error(
    system_of_equations(equation, exogenous_variables),
    "covid_5"
  )
})

test_that("dummies() at the end of the RHS still allows a trailing
equation-specific setting", {
  equation <- "y~x1+dummies(covid,1:2)[tau=1.2]"
  result <- system_of_equations(equation, exogenous_variables = c("x1", "covid_1", "covid_2"))

  expect_equal(result$equations, "y~constant+x1+covid_1+covid_2")
  expect_equal(result$equation_settings$y$tau, 1.2)
})

test_that("expand_dummies repeats a prior for every dummy", {
  expect_equal(
    expand_dummies("y~x1+{0,1}dummies(covid,1:2)"),
    "y~x1+{0,1}covid_1+{0,1}covid_2"
  )
  # a prior on another term stays where it is
  expect_equal(
    expand_dummies("y~{2,3}x1+dummies(covid,1:2)"),
    "y~{2,3}x1+covid_1+covid_2"
  )
})

test_that("system_of_equations applies a prior to every dummy in dummies()", {
  result <- system_of_equations(
    "y ~ x1 + {0.5, 2} dummies(covid, 1:3)",
    exogenous_variables = c("x1", paste0("covid_", 1:3))
  )

  expect_equal(
    result$priors[[1]],
    list(
      covid_1 = list(0.5, 2),
      covid_2 = list(0.5, 2),
      covid_3 = list(0.5, 2)
    )
  )
})

test_that("no settings yields empty list", {
  equation <- "y~x1+x2"
  expect_equal(extract_settings(equation), list())
})

test_that("extract_settings, single setting parsed correctly", {
  equation <- "y~x1[x=0.5]"
  expect_equal(extract_settings(equation), list(x = 0.5))
})

test_that("extract_settings, single setting parsed correctly", {
  equation <- "y~x1[x=c(0.5, 3)]"
  expect_equal(extract_settings(equation), list(x = c(0.5, 3)))
})

test_that("extract_settings, multiple settings parsed correctly", {
  equation <- "y~x1[x=0.5,y=2]"
  expect_equal(
    extract_settings(equation),
    list(x = 0.5, y = 2)
  )
})

test_that("extract_settings, trailing whitespace ignored", {
  equation <- "y~x1[x=0.3]   "
  expect_equal(extract_settings(equation), list(x = 0.3))
})

test_that("extract_settings, trailing whitespace ignored", {
  equation <- "[x=0.3]y~x1"
  expect_equal(extract_settings(equation), list(x = 0.3))
})

test_that("extract_settings, lists", {
  equation <- "y~x1[x=list(a=0.3, b=0.4)]"
  expect_equal(extract_settings(equation), list(x = list(a = 0.3, b = 0.4)))
})

test_that("extract_settings, strings", {
  equation <- "y~x1[a='foo',b=1]"
  res <- extract_settings(equation)
  expect_equal(res, list(a = "foo", b = 1))
})

test_that("extract_settings, not parsable throws error", {
  equation <- "y~x1[a=foo,b=1]"
  expect_error(extract_settings(equation))
})

test_that("extract_settings ignores a bracketed term without '=' (not a
setting)", {
  equation <- "y~x1+covid[1:3]"
  expect_equal(extract_settings(equation), list())
})

test_that("system_of_equations errors instead of silently dropping a
bracketed term at the end of the RHS", {
  equation <- "consp~ydispbr+covid[1:3]"
  expect_error(
    system_of_equations(equation, exogenous_variables = c("ydispbr", "covid"))
  )
})

test_that("system_of_equations rejects a malformed prior instead of silently
turning it into NA", {
  # extract_priors() runs on the raw equation and validate_priors() (which
  # already knows how to reject a ';' separator, see test-validate.R) is only
  # ever called on the equation *after* parse_equation() has stripped all
  # "{...}" prior syntax out of it -- so a malformed prior never reaches a
  # validator at all. Today this silently sets the prior's mean/variance to
  # NA (with only a generic base-R coercion warning) instead of failing
  # loudly at parse time, and the NA would otherwise only surface much later,
  # deep inside estimation.
  equation <- "consumption~{0;1000}constant+{0.4,0.1}gdp"

  expect_error(
    system_of_equations(equation, exogenous_variables = "gdp")
  )
})

test_that("system_of_equations rejects a stochastic equation that references
its own dependent variable on the right-hand side", {
  # construct_gamma_matrix() explicitly excludes the equation's own
  # endogenous variable when matching RHS terms against endogenous variables
  # (it searches endogenous_variables[-ix]), and construct_beta_matrix() only
  # matches against exogenous variables -- so a bare, un-lagged self
  # reference like "gdp" on the RHS of the "gdp" equation matches nothing and
  # is silently dropped from both matrices instead of raising an error. This
  # is almost always a typo for a lagged self reference, e.g. "gdp.L(1)".
  equations <- c(
    "gdp~gdp+x1",
    "y~gdp+x2"
  )
  exogenous_variables <- c("x1", "x2")

  expect_error(
    system_of_equations(equations, exogenous_variables)
  )
})

test_that("system_of_equations rejects a lag or index spec with a stray extra
colon instead of silently truncating it", {
  # is_valid_var()'s lag pattern ("\\.L\\([0-9:,]+\\)") accepts any run of
  # digits/colons/commas, so a malformed spec like "1:2:3" passes equation
  # validation. parse_index_spec() then does
  # `bounds <- as.integer(strsplit(part, ":")[[1]])` and only ever reads
  # bounds[1] and bounds[2], so the "3" is silently dropped and the equation
  # parses as if the user had written ".L(1:2)". dummies() guards the same
  # style of spec with a strict regex plus a tryCatch (see
  # "expand_dummies throws a clear error for a non-numeric spec" above); lag
  # notation has no equivalent guard.
  equation <- "y~gdp.L(1:2:3)+x1"

  expect_error(
    system_of_equations(equation, exogenous_variables = c("gdp", "x1"))
  )
})

test_that("system_of_equations still accepts a negative prior mean", {
  # Regression test: making validate_priors() actually run against real
  # equations (above) initially broke this, because validate_priors() used
  # to tokenize via get_variables(), whose split regex treats "-" as a term
  # separator irrespective of "{}" boundaries, tearing a negative-mean prior
  # like "{-0.4,0.1}" apart before the format check ever saw it whole.
  result <- system_of_equations(
    "consumption~{-0.4,0.1}gdp", exogenous_variables = "gdp"
  )

  expect_equal(result$priors, list(list(gdp = list(-0.4, 0.1))))
})

test_that("parse_equation errors clearly on a missing right-hand side", {
  # A trailing operator with nothing after it (e.g. "y ~") used to leave
  # `rhs` as NA, which paste0() then silently stringified into the literal
  # text "NA", surfacing far downstream as a baffling
  # "Undeclared exogenous variable: NA" instead of pointing at the actual
  # problem.
  expect_error(parse_equation("y~"), "no right-hand side")
  expect_error(parse_equation("y ~"), "no right-hand side")
  expect_error(
    system_of_equations("y~", exogenous_variables = character(0)),
    "no right-hand side"
  )
})

test_that("parse_equation errors clearly on a missing left-hand side", {
  expect_error(parse_equation("~x1"), "no left-hand side")
})

test_that("validate_thetas_exist reports which theta is missing", {
  # get_identities()'s theta/matrix consistency check used to give a single
  # generic message ("Not all thetas in weights list exist also in
  # character matrices.") with no indication of which theta or equation was
  # at fault. This is a defensive invariant check -- under normal pipeline
  # use, every theta it validates was extracted directly from the very
  # matrices it checks against, so it should never actually fire on real
  # user input (validate_completeness() already rules out undeclared or
  # mismatched variables earlier in the pipeline). It exists in case a
  # future change to construct_gamma_matrix()/construct_beta_matrix() ever
  # desynchronizes the two, so the test constructs a mismatch directly
  # rather than trying to reach it through system_of_equations().
  expect_no_error(
    validate_thetas_exist(
      c("theta1_2"),
      matrix("theta1_2", 1, 1),
      matrix(character(0), 0, 0)
    )
  )

  expect_error(
    validate_thetas_exist(
      c("theta1_2", "theta9_9"),
      matrix("theta1_2", 1, 1),
      matrix(character(0), 0, 0)
    ),
    "theta9_9"
  )
})
