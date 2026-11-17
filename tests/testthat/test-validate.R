test_that("validate_system_of_equations processes valid equations correctly", {
  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+42*consumption.L(2)",
    "investment~constant+gdp+investment.L(1)-real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==0.5*manufacturing+0.5*service",
    "real_interest_rate==1*nominal_interest_rate-1*inflation_rate"
  )
  endogenous_variables <- c(
    "consumption", "investment", "current_account", "gdp", "manufacturing",
    "service", "real_interest_rate"
  )
  exogenous_variables <- c(
    "world_gdp", "nominal_interest_rate", "inflation_rate", "population"
  )
  predetermined_variables <- c(
    "consumption.L(1)", "consumption.L(2)", "investment.L(1)", "current_account.L(1)",
    "manufacturing.L(1)", "service.L(1)", "population"
  )

  object <- structure(
    list(
      equations = equations,
      endogenous_variables = endogenous_variables,
      exogenous_variables = exogenous_variables,
      predetermined_variables = predetermined_variables
    ),
    class = "koma_seq"
  )

  expect_no_error(validate_system_of_equations(object))
  expect_no_error(validate_completeness(equations, exogenous_variables))
})

test_that("validate_system_of_equations processes valid equations with priors
correctly", {
  equations <- c(
    "consumption~{0,1000}constant+{0.4,0.1}gdp+{0.9,10}consumption.L(1)+{0,1000}consumption.L(2)+{3,0.001}",
    "investment~constant+gdp+investment.L(1)-real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==0.5*manufacturing+0.5*service",
    "real_interest_rate==1*nominal_interest_rate-1*inflation_rate"
  )
  endogenous_variables <- c(
    "consumption", "investment", "current_account", "gdp", "manufacturing",
    "service", "real_interest_rate"
  )
  exogenous_variables <- c(
    "world_gdp", "nominal_interest_rate", "inflation_rate", "population"
  )
  predetermined_variables <- c(
    "consumption.L(1)", "consumption.L(2)", "investment.L(1)", "current_account.L(1)",
    "manufacturing.L(1)", "service.L(1)", "population"
  )

  object <- structure(
    list(
      equations = equations,
      endogenous_variables = endogenous_variables,
      exogenous_variables = exogenous_variables,
      predetermined_variables = predetermined_variables
    ),
    class = "koma_seq"
  )

  expect_no_error(validate_system_of_equations(object))
  expect_no_error(validate_completeness(equations, exogenous_variables))
})

test_that("validate_completeness throws error on undeclared exogenous", {
  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+42*consumption.L(2)",
    "investment~constant+gdp+investment.L(1)-real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==manufacturing+service",
    "real_interest_rate==1*nominal_interest_rate-1*inflation_rate"
  )
  exogenous_variables <- c(
    "world_gdp", "nominal_interest_rate"
  )

  # undeclared exogenous: "population", "inflation_rate"
  expect_error(
    validate_completeness(equations, exogenous_variables),
    "Undeclared exogenous variables"
  )
})

test_that("validate_completeness throws error on redundantly specified exogenous", {
  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+42*consumption.L(2)",
    "investment~constant+gdp+investment.L(1)-real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==manufacturing+service",
    "real_interest_rate==1*nominal_interest_rate-1*inflation_rate"
  )
  exogenous_variables <- c(
    "world_gdp", "nominal_interest_rate", "population", "inflation_rate",
    "not_in_system"
  )

  # undeclared exogenous: "population", "inflation_rate"
  expect_error(
    validate_completeness(equations, exogenous_variables),
    "Redundant exogenous"
  )
})

test_that("validate_system_of_equations does not throw error with correctly
defined weights", {
  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+consumption.L(2)",
    "investment~constant+gdp+investment.L(1)+real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==(nom_manufacturing/nom_gdp)*manufacturing+(nom_service/nom_gdp)*service",
    "real_interest_rate==1*nominal_interest_rate-1*inflation_rate"
  )

  # Vector of exogenous variables
  exogenous_variables <- c(
    "nominal_interest_rate", "inflation_rate",
    "world_gdp", "population"
  )

  endogenous_variables <- c(
    "consumption", "investment", "current_account", "manufacturing",
    "service", "gdp", "real_interest_rate"
  )

  predetermined_variables <- c(
    "consumption.L(1)", "consumption.L(2)", "investment.L(1)", "current_account.L(1)",
    "manufacturing.L(1)", "service.L(1)"
  )

  object <- structure(
    list(
      equations = equations,
      endogenous_variables = endogenous_variables,
      exogenous_variables = exogenous_variables,
      predetermined_variables = predetermined_variables
    ),
    class = "koma_seq"
  )

  expect_no_error(validate_system_of_equations(object))
})

test_that("validate_system_of_equations variable cannot be endogenous aswell as
 exogenous", {
  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+42*consumption.L(2)",
    "investment~constant+gdp+investment.L(1)-real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==0.5*manufacturing+0.5*service",
    "real_interest_rate==1*nominal_interest_rate-1*inflation_rate"
  )
  endogenous_variables <- c(
    "consumption", "investment", "current_account", "gdp", "manufacturing",
    "service", "real_interest_rate"
  )
  exogenous_variables <- c(
    "real_interest_rate", "world_gdp", "nominal_interest_rate", "inflation_rate"
  )
  predetermined_variables <- c(
    "consumption.L(1)", "consumption.L(2)", "investment.L(1)", "current_account.L(1)",
    "manufacturing.L(1)", "service.L(1)", "population"
  )

  object <- structure(
    list(
      equations = equations,
      endogenous_variables = endogenous_variables,
      exogenous_variables = exogenous_variables,
      predetermined_variables = predetermined_variables
    ),
    class = "koma_seq"
  )
  expect_error(
    validate_system_of_equations(object),
    "An exogenous variable cannot also be"
  )
})

test_that("validate_system_of_equations throws error when no stochastic equation
in SEM", {
  equations <- c(
    "gdp==manufacturing+service",
    "real_interest_rate==1*nominal_interest_rate-1*inflation_rate"
  )
  endogenous_variables <- c(
    "gdp", "real_interest_rate"
  )
  exogenous_variables <- c(
    "manufacturing", "service", "nominal_interest_rate", "inflation_rate"
  )
  predetermined_variables <- c()

  object <- structure(
    list(
      equations = equations,
      endogenous_variables = endogenous_variables,
      exogenous_variables = exogenous_variables,
      predetermined_variables = predetermined_variables
    ),
    class = "koma_seq"
  )
  expect_error(
    validate_system_of_equations(object),
    "No stochastic equation detected"
  )
})

test_that("validate_system_of_equations throws an error when endogenous or
exogenous variables not unique", {
  equations <- c(
    "consumption~constant+gdp+consumption.L(1)+42*consumption.L(2)",
    "investment~constant+gdp+investment.L(1)-real_interest_rate",
    "current_account~constant+current_account.L(1)+world_gdp",
    "manufacturing~constant+manufacturing.L(1)+world_gdp",
    "service~constant+service.L(1)+population+gdp",
    "gdp==0.5*manufacturing+0.5*service",
    "real_interest_rate==1*nominal_interest_rate-1*inflation_rate"
  ) # Duplicate "consumption"
  endogenous_variables <- c(
    "real_interest_rate", "consumption", "consumption", "investment",
    "current_account", "gdp", "manufacturing", "service"
  )
  exogenous_variables <- c(
    "world_gdp", "nominal_interest_rate", "inflation_rate"
  )
  predetermined_variables <- c(
    "consumption.L(1)", "consumption.L(2)", "investment.L(1)", "current_account.L(1)",
    "manufacturing.L(1)", "service.L(1)", "population"
  )

  object <- structure(
    list(
      equations = equations,
      endogenous_variables = endogenous_variables,
      exogenous_variables = exogenous_variables,
      predetermined_variables = predetermined_variables
    ),
    class = "koma_seq"
  )
  expect_error(
    validate_system_of_equations(object),
    "Declared endogenous variables are not unique."
  )

  endogenous_variables <- c(
    "consumption", "investment", "current_account", "gdp",
    "manufacturing", "service"
  )
  # Duplicate "world_gdp"
  exogenous_variables <- c(
    "real_interest_rate", "world_gdp", "world_gdp", "nominal_interest_rate",
    "inflation_rate"
  )

  object <- structure(
    list(
      equations = equations,
      endogenous_variables = endogenous_variables,
      exogenous_variables = exogenous_variables,
      predetermined_variables = predetermined_variables
    ),
    class = "koma_seq"
  )
  expect_error(
    validate_system_of_equations(object),
    "Declared exogenous variables are not unique."
  )
})

test_that("validate_system_of_equations throws error for duplicate dependent
variables", {
  equations <- c(
    "consumption~constant+gdp",
    "consumption~constant+investment"
  )
  endogenous_variables <- c("consumption", "consumption")
  exogenous_variables <- c("gdp", "investment")
  predetermined_variables <- c()

  object <- structure(
    list(
      equations = equations,
      endogenous_variables = endogenous_variables,
      exogenous_variables = exogenous_variables,
      predetermined_variables = predetermined_variables
    ),
    class = "koma_seq"
  )
  expect_error(
    validate_system_of_equations(object),
    "Declared endogenous variables are not unique"
  )
})

# Validate priors
test_that("validate_priors", {
  equation <- "consumption~{0,1000}constant+{0.4,0.1}gdp+{0.9,10}consumption.L(1)+{0,1000}consumption.L(2)+{3,0.001}"
  expect_no_error(validate_priors(equation))

  # no priors specified
  equation <- "consumption~constant+gdp+consumption.L(1)+consumption.L(2)"
  expect_no_error(validate_priors(equation))

  # missing prior before constant
  equation <- "consumption~constant+{0.4,0.1}gdp+{0.9,10}consumption.L(1)+{0,1000}consumption.L(2)+{3,0.001}"
  expect_no_error(validate_priors(equation))

  # misspecified prior (numbers seperated by ;)
  equation <- "consumption~{0;1000}constant+{0.4,0.1}gdp+{0.9,10}consumption.L(1)+{0,1000}consumption.L(2)+{3,0.001}"
  expect_error(validate_priors(equation))

  # misspecified prior (no seperation of mean and variance)
  equation <- "consumption~constant+{0.4,0.1}gdp+{0.9,10}consumption.L(1)+{01000}consumption.L(2)+{3,0.001}"
  expect_error(validate_priors(equation))

  # two misspecified priors
  equation <- "consumption~{0;1000}constant+{0.40.1}gdp+{0.9,10}consumption.L(1)+{0,1000}consumption.L(2)+{3,0.001}"
  expect_error(validate_priors(equation))

  equation <- "{1,3}consumption~{0,1}constant+{0.4,0.1}gdp+{0.9,10}consumption.L(1)+{0,1000}consumption.L(2)+{3,0.001}"
  expect_error(validate_priors(equation))
})

test_that("validate_priors accepts a negative prior mean", {
  # validate_priors() used to extract terms via get_variables(), whose split
  # regex treats "-" as a term separator with no regard for "{}" boundaries,
  # so "{-0.4,0.1}gdp" was torn into "{" and "0.4,0.1}gdp" before the prior
  # format was ever checked, and a legitimate negative-mean prior -- which
  # extract_priors() has always supported -- was wrongly rejected.
  expect_no_error(validate_priors("consumption~{-0.4,0.1}gdp"))
  # leading-dot decimal without an integer part, also supported by
  # extract_priors()
  expect_no_error(validate_priors("consumption~{-.4,.1}gdp"))
})

test_that("validate_priors rejects a prior variance that is not positive", {
  # A negative variance used to pass, and the sampler then pushed the
  # coefficient away from the prior mean instead of towards it.
  expect_error(
    validate_priors("consumption~{0,-0.01}gdp"),
    "\\{0,-0.01\\}"
  )
  expect_error(validate_priors("consumption~{0,0}gdp"), "\\{0,0\\}")
  # the same applies to the scale of the error term prior
  expect_error(validate_priors("consumption~gdp+{3,-0.001}"), "\\{3,-0.001\\}")
})

test_that("validate_priors reports the full malformed prior, not a
fragment truncated at a '-'", {
  # Same root cause as above: get_variables()'s hyphen-splitting used to cut
  # "{0-1000}constant" into "{0" and "1000}constant" before the format check
  # ran, so the abort message showed only the truncated fragment "{0" instead
  # of the user's actual (invalid) input.
  expect_error(
    validate_priors("consumption~{0-1000}constant+{0.4,0.1}gdp"),
    "\\{0-1000\\}",
    fixed = FALSE
  )
})

# Validate single equations
test_that("validate_sys_eq_priors accepts the priors of a new system", {
  sys_eq <- system_of_equations(
    "consumption ~ {0,1000}1 + {0.4,0.1}gdp + {0.9,10}consumption.L(1:2) + {3,0.001},
    gdp == 0.5*consumption + 0.5*x",
    exogenous_variables = "x"
  )
  expect_true(validate_sys_eq_priors(sys_eq))

  # priors changed by hand to something valid
  sys_eq$priors[[1]]$gdp <- list(-0.2, 5)
  sys_eq$priors[[1]]$constant <- NULL
  expect_true(validate_sys_eq_priors(sys_eq))
})

test_that("validate_sys_eq_priors rejects invalid priors set by hand", {
  sys_eq <- system_of_equations(
    "consumption ~ {0.4,0.1}gdp + consumption.L(1),
    gdp == 0.5*consumption + 0.5*x",
    exogenous_variables = "x"
  )

  # a term that is not in the equation
  invalid <- sys_eq
  invalid$priors[[1]]$gpd <- list(0, 1)
  expect_error(validate_sys_eq_priors(invalid), "consumption.*gpd")

  # variance that is not positive
  invalid <- sys_eq
  invalid$priors[[1]]$gdp <- list(0.4, -0.1)
  expect_error(validate_sys_eq_priors(invalid), "consumption.*gdp")

  # missing or non-numeric values
  invalid <- sys_eq
  invalid$priors[[1]]$gdp <- list(NA_real_, 0.1)
  expect_error(validate_sys_eq_priors(invalid), "consumption.*gdp")
  invalid$priors[[1]]$gdp <- list(0.4)
  expect_error(validate_sys_eq_priors(invalid), "consumption.*gdp")
  invalid$priors[[1]]$gdp <- list("0.4", 0.1)
  expect_error(validate_sys_eq_priors(invalid), "consumption.*gdp")

  # the messages say what the two numbers are
  invalid <- sys_eq
  invalid$priors[[1]]$gdp <- list(0.4, 0)
  expect_error(validate_sys_eq_priors(invalid), "list(mean, variance)", fixed = TRUE)
  invalid <- sys_eq
  invalid$priors[[1]]$epsilon <- list(3, -1)
  expect_error(validate_sys_eq_priors(invalid), "list(df, scale)", fixed = TRUE)

  # unnamed prior
  invalid <- sys_eq
  invalid$priors[[1]] <- list(list(0.4, 0.1))
  expect_error(validate_sys_eq_priors(invalid), "consumption")

  # prior on an identity
  invalid <- sys_eq
  invalid$priors[[2]] <- list(consumption = list(0.5, 1))
  expect_error(validate_sys_eq_priors(invalid), "gdp.*identit")

  # not one entry per equation
  invalid <- sys_eq
  invalid$priors <- invalid$priors[1]
  expect_error(validate_sys_eq_priors(invalid), "one entry per equation")
})

test_that("validate_equation processes valid R variable names correctly", {
  equation <- c("consumption123~constant+0.5*manufacturing+gdp")
  expect_true(validate_equation(equation))
})

test_that("validate_equation processes valid equation with priors correctly", {
  equation <- "consumption~constant+gdp+consumption.L(1)+consumption.L(2)"
  expect_true(validate_equation(equation))
})

test_that("validate_equation throws error for invalid structure", {
  equation <- c("consumption=constant+gdp") # Missing '=='
  expect_error(validate_equation(equation), "Invalid equation structure")
})

test_that("validate_equation throws error for invalid left variable name", {
  equation <- c("consumption 1~constant+gdp") # Space in variable name
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for duplicate regressors", {
  equation <- c("consumption~constant+gdp+gdp+consumption.L(1)")
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for left variable that is numeric", {
  equation <- c("123~constant+gdp")
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for variable name with special
characters", {
  equation <- c("consumption@123~constant+gdp")
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for invalid right-side number-only
component", {
  equation <- c("consumption~constant+123")
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for right-side multiplication with
non-numeric first component", {
  equation <- c("consumption~constant-gdp*5")
  expect_error(validate_equation(equation))
})

test_that("validate_equation for weight definition", {
  equation <- "gdp==(nom_manufacturing/nom_gdp)*manufacturing+(nom_service/nom_gdp)*service"
  expect_true(validate_equation(equation))
})

test_that("validate_equation throws error for right-side multiplication with
both components as numbers", {
  equation <- c("consumption==constant-10*5")
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for invalid right-side operator", {
  equation <- c("consumption==constant-10/5")
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for invalid right-side single
component variable", {
  equation <- c("consumption~constant+123gdp")
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for right-side variables with invalid
first component during multiplication", {
  equation <- c("consumption~constant+gdp*income")
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for right-side variables with invalid
second component during multiplication", {
  equation <- c("consumption~constant+2*123income")
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for right-side variables with too
many components separated by '*'", {
  equation <- c("consumption~constant+2*income*gdp")
  expect_error(validate_equation(equation))
})

test_that("validate_equation throws error for a bracket-indexed variable
(indexed-variable syntax is not supported)", {
  equation <- c("consumption~constant+gdp+covid[1:3]")
  expect_error(validate_equation(equation))
})

test_that("validate_restrictions accepts valid restrictions", {
  endogenous <- c("gdp", "manufacturing")

  expect_null(validate_restrictions(NULL, endogenous, 4))
  expect_equal(validate_restrictions(list(), endogenous, 4), list())

  restrictions <- list(
    gdp = list(value = c(0.5, 0.7), horizon = c(1, 3)),
    manufacturing = list(horizon = 4L, value = 1)
  )
  expect_equal(validate_restrictions(restrictions, endogenous, 4), restrictions)
})

test_that("validate_restrictions rejects malformed restrictions", {
  endogenous <- c("gdp", "manufacturing")
  check <- function(restrictions, pattern) {
    expect_error(
      validate_restrictions(restrictions, endogenous, 4),
      pattern,
      class = "rlang_error"
    )
  }

  check(c(gdp = 0.5), "named list")
  check(data.frame(value = 0.5, horizon = 1), "named list")
  check(list(list(value = 0.5, horizon = 1)), "named after")
  check(
    list(gdp = list(value = 0.5, horizon = 1), gdp = list(value = 1, horizon = 2)),
    "Duplicate restrictions"
  )
  check(list(gdp = 0.5), "value.*horizon")
  check(list(gdp = list(value = 0.5)), "value.*horizon")
  check(list(gdp = list(value = "0.5", horizon = 1)), "numeric")
  check(list(gdp = list(value = c(0.5, 0.7), horizon = 1)), "same, non-zero length")
  check(list(gdp = list(value = numeric(0), horizon = numeric(0))), "same, non-zero length")
  check(list(gdp = list(value = NA_real_, horizon = 1)), "missing or infinite")
  check(list(gdp = list(value = 0.5, horizon = 0)), "between 1 and 4")
  check(list(gdp = list(value = 0.5, horizon = 5)), "between 1 and 4")
  check(list(gdp = list(value = 0.5, horizon = 1.5)), "whole numbers")
  check(list(gdp = list(value = c(0.5, 0.7), horizon = c(2, 2))), "duplicates")
})

test_that("validate_restrictions drops non-endogenous variables with one warning", {
  restrictions <- list(
    gdp = list(value = 0.5, horizon = 1),
    consumption = list(value = 0.5, horizon = 1)
  )

  expect_warning(
    out <- validate_restrictions(restrictions, "gdp", 4),
    "consumption"
  )
  expect_equal(out, restrictions["gdp"])
})

test_that("validate_adjustments expands decaying adjustments", {
  endogenous <- c("manufacturing", "service", "gdp")

  expect_null(validate_adjustments(NULL, endogenous, "gdp", 4))
  expect_equal(validate_adjustments(list(), endogenous, "gdp", 4), list())

  # decay from the first forecast period
  expect_equal(
    validate_adjustments(
      list(manufacturing = list(value = 0.5, decay = 0.6)), endogenous, "gdp", 4
    ),
    list(manufacturing = list(horizon = 1:4, value = 0.5 * 0.6^(0:3)))
  )
  # decay from a later period
  expect_equal(
    validate_adjustments(
      list(service = list(value = 1, decay = 0.5, horizon = 3)), endogenous, "gdp", 4
    ),
    list(service = list(horizon = 3:4, value = c(1, 0.5)))
  )
  # immediate adjustments are kept
  adjustments <- list(service = list(value = c(0.2, 0.1), horizon = c(1, 2)))
  expect_equal(validate_adjustments(adjustments, endogenous, "gdp", 4), adjustments)
  # starting at the last residual is accepted before the residual is known
  expect_no_error(validate_adjustments(
    list(service = list(init = "last", decay = 0.6, horizon = 2)), endogenous, "gdp", 4
  ))
})

test_that("validate_adjustments rejects malformed adjustments", {
  endogenous <- c("manufacturing", "service", "gdp")
  check <- function(adjustments, pattern) {
    expect_error(
      validate_adjustments(adjustments, endogenous, "gdp", 4),
      pattern,
      class = "rlang_error"
    )
  }

  check(list(gdp = list(value = 0.5, horizon = 1)), "identit")
  check(list(service = list(value = 0.5, horizon = 1, scale = 2)), "scale")
  check(list(service = list(value = c(0.5, 0.4), decay = 0.6)), "single")
  check(list(service = list(value = 0.5, decay = 1.5)), "between 0 and 1")
  check(list(service = list(value = 0.5, decay = NA_real_)), "between 0 and 1")
  check(list(service = list(value = 0.5, decay = 0.6, horizon = 5)), "between 1 and 4")
  check(list(service = list(value = 0.5, decay = 0.6, horizon = 1:2)), "single")
  check(list(service = list(value = 0.5, horizon = 5)), "Invalid adjustment.*between 1 and 4")
  check(list(service = list(value = 0.5)), "value.*horizon")
  check(list(service = list(init = "first", decay = 0.6)), "last")
  check(list(service = list(init = "last", value = 0.5, decay = 0.6)), "either")
  check(list(service = list(init = "last")), "decay")
  check(
    list(service = list(init = "last", decay = 0.6, horizon = 1:2)), "single"
  )
  check(
    list(service = list(value = 0.5, horizon = 1), service = list(value = 1, horizon = 2)),
    "Duplicate adjustments"
  )
})

test_that("identities of exogenous variables cannot be contemporaneous regressors", {
  exogenous <- c("lrate", "srate", "x")

  expect_error(
    system_of_equations(
      "y ~ spread + x + y.L(1),
      spread == 1*lrate - 1*srate",
      exogenous
    ),
    "spread.*depends only on exogenous or lagged",
    class = "rlang_error"
  )

  # Also through another identity of exogenous variables
  expect_error(
    system_of_equations(
      "y ~ total + y.L(1),
      spread == lrate - srate,
      total == spread + x",
      exogenous
    ),
    "total.*is a regressor in the equation of \"y\""
  )

  # Fine as a lagged regressor, without being a regressor, or when the
  # identity contains a stochastic endogenous variable
  expect_no_error(system_of_equations(
    "y ~ spread.L(1) + x, spread == lrate - srate",
    exogenous
  ))
  expect_no_error(system_of_equations(
    "y ~ x + y.L(1), spread == lrate - srate",
    exogenous
  ))
  expect_no_error(system_of_equations(
    "y ~ x + y.L(1), z ~ gap + x, gap == y - lrate",
    c("lrate", "x")
  ))
})

test_that("validate_adjustments drops non-endogenous variables with one warning", {
  adjustments <- list(
    service = list(value = 0.5, horizon = 1),
    consumption = list(value = 0.5, horizon = 1)
  )

  expect_warning(
    out <- validate_adjustments(adjustments, c("service", "gdp"), "gdp", 4),
    "consumption"
  )
  expect_equal(out, adjustments["service"])
})
