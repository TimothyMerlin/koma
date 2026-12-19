#' Validate that Endogenous Variables Are Declared Only Once
#'
#' An endogenous variable may be defined by exactly one equation: either a
#' stochastic equation (`~`) or an identity (`==`), never both, and never
#' twice. This is checked eagerly, right after `endogenous_variables` is
#' derived from `equations` and before the gamma/beta matrices and identities
#' are built from them, because a duplicate at that stage does not fail
#' cleanly -- it produces mismatched matrix dimensions and surfaces later as
#' an unrelated, low-level internal error deep in identity/weight
#' construction.
#'
#' @param equations A character vector of equations, positionally aligned
#' with `endogenous_variables` (i.e. `endogenous_variables[i]` is the LHS
#' variable of `equations[i]`), as is the case right after
#' [get_endogenous_variables()] has been applied to `equations`.
#' @param endogenous_variables A character vector of endogenous variable
#' names, as returned by [get_endogenous_variables()].
#' @param call The environment from which the error is called.
#'
#' @return Invisibly `TRUE` if no conflicting or duplicate declarations are
#' found.
#' @keywords internal
validate_unique_endogenous_variables <- function(equations, endogenous_variables,
                                                  call = rlang::caller_env()) {
  duplicated_vars <- unique(endogenous_variables[duplicated(endogenous_variables)])

  if (length(duplicated_vars) == 0) {
    return(invisible(TRUE))
  }

  for (var in duplicated_vars) {
    conflicting_equations <- equations[endogenous_variables == var]
    is_stochastic <- grepl("~", conflicting_equations)

    if (any(is_stochastic) && any(!is_stochastic)) {
      cli::cli_abort(
        c(
          "!" = "{.val {var}} is declared as both a stochastic equation and an identity.",
          "x" = paste(conflicting_equations, collapse = " and "),
          "i" = "A variable can either be estimated with an error term
          ({.code ~}) or defined exactly by an identity ({.code ==}), not both.",
          ">" = "Remove one of the two equations for {.val {var}}."
        ),
        call = call
      )
    }
  }

  cli::cli_abort(
    c(
      "Declared endogenous variables are not unique.",
      "x" = paste(duplicated_vars, collapse = ", "),
      "i" = "Ensure that each endogenous variable is declared only once."
    ),
    call = call
  )
}

#' Validate Equations
#'
#' This function validates a character vector of equations, ensuring that they
#' adhere to a specific format.
#' The equations should be in the format "left_variable==right_variables", where
#' right variables can be separated by '+', '-', or '*'. The function checks for
#' valid equation structure, valid variable names, no duplicate regressors in a
#' single equation, and no duplicate dependent variables across all equations.
#'
#' @return Returns object.
#' @keywords internal
validate_system_of_equations <- function(x) {
  stopifnot(is_system_of_equations(x))

  equations <- x$equations
  endogenous_variables <- x$endogenous_variables
  exogenous_variables <- x$exogenous_variables

  # Check if all exogenous variables have been declared
  variables <- get_variables(equations)
  variables <- unlist(variables)

  if (any(exogenous_variables %in% endogenous_variables)) {
    stop(
      "An exogenous variable cannot also be endogenous: ",
      paste(
        exogenous_variables[exogenous_variables %in% endogenous_variables],
        collapse = ", "
      )
    )
  }

  if (length(grep("~", equations)) == 0) {
    cli::cli_abort(c(
      "No stochastic equation detected in the system of equations.",
      "i" = "Ensure that at least one equation uses the '~' syntax to ",
      "indicate a stochastic relationship.",
      "For example: 'Y ~ X'."
    ))
  }

  # Check for duplicate endogenous or exogenous
  duplicated_endogenous <- endogenous_variables[duplicated(endogenous_variables)]
  if (length(duplicated_endogenous) > 0) {
    cli::cli_abort(c(
      "Declared endogenous variables are not unique.",
      "x" = paste(duplicated_endogenous, collapse = ", "),
      "i" = "Ensure that each endogenous variable is declared only once."
    ))
  }

  duplicated_exogenous <- exogenous_variables[duplicated(exogenous_variables)]
  if (length(duplicated_exogenous) > 0) {
    stop(
      "Declared exogenous variables are not unique. Duplicates: ",
      paste(unique(duplicated_exogenous), collapse = ", ")
    )
  }

  # Check for duplicate dependent variables
  left_vars_all <- unlist(lapply(
    equations,
    function(equation) unlist(strsplit(equation, "=="))[1]
  ))
  if (length(left_vars_all) != length(unique(left_vars_all))) {
    stop("Duplicate dependent variables found.")
  }

  validate_identity_lag_collinearity(
    x$identities, x$predetermined_variables,
    call = rlang::caller_env()
  )

  validate_exogenous_identity_regressors(x, call = rlang::caller_env())

  return(TRUE)
}

#' Validate that Identities of Exogenous Variables Are Not Regressors
#'
#' An identity whose right-hand side contains no stochastic endogenous
#' variable at time `t` (only exogenous and lagged variables, or other such
#' identities) is endogenous by construction but is an exact linear
#' combination of the exogenous and lagged variables. Used as a contemporaneous
#' regressor in a stochastic equation, its reduced-form residual is zero, and
#' the estimation fails with a singular covariance matrix. Because this
#' depends only on the specification, it is checked here.
#'
#' @param x A `koma_seq` object.
#' @param call The environment from which the error is called.
#' @keywords internal
validate_exogenous_identity_regressors <- function(x,
                                                   call = rlang::caller_env()) {
  gamma <- x$character_gamma_matrix
  identities <- names(x$identities)

  # Identities that, directly or through other identities, depend on no
  # stochastic endogenous variable at time t
  exogenous_identities <- character()
  repeat {
    candidates <- setdiff(identities, exogenous_identities)
    found <- Filter(function(id) {
      components <- rownames(gamma)[gamma[, id] != "0" & rownames(gamma) != id]
      all(components %in% exogenous_identities)
    }, candidates)
    if (length(found) == 0) break
    exogenous_identities <- c(exogenous_identities, found)
  }

  stochastic <- setdiff(colnames(gamma), identities)
  offending <- lapply(exogenous_identities, function(id) {
    stochastic[gamma[id, stochastic] != "0"]
  })
  names(offending) <- exogenous_identities
  offending <- Filter(length, offending)

  if (length(offending) == 0) {
    return(invisible(TRUE))
  }

  details <- vapply(names(offending), function(id) {
    cli::format_inline(
      "{.val {id}} ({.code {x$identities[[id]]$equation}}) is a regressor in
      the equation{?s} of {.val {offending[[id]]}}."
    )
  }, character(1))
  details <- gsub("\\{", "{{", details)
  details <- gsub("\\}", "}}", details)
  ids <- names(offending)

  cli::cli_abort(
    c(
      "!" = "The identit{?y/ies} {.val {ids}} {?is/are} used as {?a/}
      contemporaneous regressor{?s} but {?depends/depend} only on exogenous
      or lagged variables.",
      stats::setNames(details, rep("x", length(details))),
      "i" = "Such an identity is an exact linear combination of the exogenous
      and lagged variables, so it cannot be estimated as an endogenous
      regressor (the system becomes singular).",
      ">" = "Remove the identity and declare {.val {ids}} as
      {?an exogenous variable/exogenous variables} instead, or use {?its/their} components directly as
      regressors."
    ),
    call = call
  )
}

#' Validate that Lagged Identities Are Not Collinear with Their Components
#'
#' An identity holds exactly (no error term), so for any lag `k`,
#' `identity.L(k)` is an exact linear combination of `component_1.L(k), ...,
#' component_n.L(k)`. If `identity.L(k)` is used as a predetermined variable
#' in one equation while *every* one of its components is *also* lagged by
#' `k` somewhere else in the system, the resulting `x_matrix` is guaranteed
#' to be rank-deficient -- independent of the data. Because this only depends
#' on the equation specification (which variables are components of which
#' identity, and which lags are used where), it can be, and is, checked
#' eagerly here rather than deferred to estimation time.
#'
#' Identities with dynamic (data-derived) weights are skipped: their weights
#' can vary over time, so the exact dependency cannot be guaranteed from the
#' specification alone. [validate_full_rank()] still catches those
#' numerically once data is available.
#'
#' @param identities A list of identities, as returned by [get_identities()].
#' @param predetermined_variables A character vector of lagged variable
#' names, as returned by [parse_lags()].
#' @param call The environment from which the error is called.
#' @keywords internal
validate_identity_lag_collinearity <- function(identities, predetermined_variables,
                                               call = rlang::caller_env()) {
  for (id in names(identities)) {
    weights <- identities[[id]]$weights
    if (!all(vapply(weights, is.numeric, logical(1)))) {
      next # dynamic (data-derived) weights: cannot verify symbolically
    }

    components <- names(identities[[id]]$components)
    lag_pattern <- paste0("^", id, "\\.L\\((\\d+)\\)$")
    id_lags <- predetermined_variables[grepl(lag_pattern, predetermined_variables)]

    for (id_lag in id_lags) {
      lag <- sub(lag_pattern, "\\1", id_lag)
      component_lags <- paste0(components, ".L(", lag, ")")

      if (all(component_lags %in% predetermined_variables)) {
        cli::cli_abort(
          c(
            "!" = "{.val {id_lag}} is exactly collinear with
            {.val {component_lags}}.",
            "x" = "{.val {id}} is an identity ({.code {identities[[id]]$equation}}), which
            holds exactly, so its lag is an exact linear combination of the same lags of
            its components.",
            "i" = "Both {.val {id_lag}} and {.val {component_lags}} are used as
            predetermined variables in this system.",
            ">" = "Remove one of the dependent variables, or avoid lagging both the
            identity and its components."
          ),
          call = call
        )
      }
    }
  }

  invisible(TRUE)
}

#' Validate Individual Equation
#'
#' This function validates an individual equation to ensure that it follows a
#' specific structure. The expected format for the equation is "left_variable ==
#' right_variables", where `right_variables` can be a combination of variables
#' separated by '+', '-', or '*'. The function checks the following:
#' - Validity of the variable names.
#' - Correct structure (exactly one '==' separator).
#' - Stochastic error term `epsilon` must be the last element.
#' - Duplicate regressors within a single equation are not allowed.
#'
#' @param equation A character string representing an equation in the format
#' "left_variable == right_variables".
#'
#' @return Logical. Returns `TRUE` if the equation is valid.
#' Throws an error with a specific message if any checks fail.
#' @keywords internal
validate_equation <- function(equation) {
  parts <- unlist(strsplit(equation, "==|~"))
  if (length(parts) != 2) {
    cli::cli_abort("Invalid equation structure: {equation}")
  }

  error_msg <- function(var, msg) {
    cli::cli_abort(c(
      "!" = "In Equation: {equation}. Invalid variable: {var}.",
      "i" = "Reason: {msg}"
    ))
  }

  left_var <- trimws(parts[1])
  if (!is_valid_var(left_var)) {
    error_msg(left_var, "Left side variable is invalid")
  }

  right_vars <- strsplit(parts[2], "[\\+\\-]")[[1]]
  right_vars <- lapply(right_vars, function(v) {
    list(
      original = trimws(v),
      split = unlist(strsplit(v, "[\\*]"))
    )
  })

  lapply(right_vars, function(rv) {
    validate_var_term(rv, error_msg)
  })

  # Reject an un-lagged self reference to the equation's own dependent
  # variable, e.g. "gdp ~ gdp + x1". construct_gamma_matrix() excludes the
  # equation's own endogenous variable when matching RHS terms against
  # endogenous variables, so a bare self reference like this matches nothing
  # and is silently dropped from the gamma/beta matrices instead of erroring.
  # This is almost always a typo for a lagged self reference like
  # "gdp.L(1)".
  left_var_base <- gsub("\\([^)]*\\)\\*", "", left_var)
  lapply(right_vars, function(rv) {
    var_name <- rv$split[length(rv$split)]
    if (identical(var_name, left_var_base)) {
      error_msg(
        rv$original,
        paste0(
          "Equation for '", left_var_base, "' references itself on the ",
          "right-hand side without a lag; did you mean '", left_var_base,
          ".L(1)'?"
        )
      )
    }
  })

  canon <- sapply(right_vars, function(rv) {
    gsub("\\s+", "", rv$original)
  })
  if (length(unique(canon)) < length(canon)) {
    cli::cli_abort("Duplicate regressors found in: {equation}")
  }

  TRUE
}

validate_var_term <- function(rv, error_msg) {
  split <- rv$split
  n_split <- length(split)

  if (n_split == 0) {
    return(TRUE)
  } else if (n_split == 1) {
    if (rv$original %in% c("1", "0")) {
      return(invisible(TRUE))
    }
    if (!is_valid_var(split)) {
      error_msg(rv$original, "Invalid single component variable")
    }
  } else if (n_split == 2) {
    valid_expr <- grepl("^\\(.*\\)$", split[1])
    valid_num <- grepl("^[0-9]+(?:\\.[0-9]+)?$", split[1])
    if (!(valid_expr || valid_num)) {
      error_msg(
        rv$original,
        "Weight must be a number or expression in parentheses"
      )
    }
    if (!is_valid_var(split[2])) {
      error_msg(
        rv$original,
        "Invalid variable name in weighted term"
      )
    }
  } else {
    error_msg(
      rv$original,
      "Invalid structure: too many components separated by '*'"
    )
  }
}

is_valid_var <- function(name) {
  # Remove weight and prior syntax
  name <- gsub("\\([^)]*\\)\\*", "", name)
  name <- gsub("\\{[^}]*\\}", "", name)

  # Pattern for standard syntax: var, var.L(1)
  pattern1 <- "^[a-zA-Z][a-zA-Z0-9_]*(\\.L\\([0-9:,]+\\))?$"

  # Pattern for lag() syntax, e.g. lag(investment,2:3)
  pattern2 <- "^lag\\([[:space:]]*[a-zA-Z][a-zA-Z0-9_]*[[:space:]]*,[[:space:]]*"
  pattern2 <- paste0(pattern2, "[0-9]+(:[0-9]+)?[[:space:]]*\\)$")

  valid1 <- grepl(pattern1, name)
  valid2 <- grepl(pattern2, name)
  not_number <- !grepl("^[0-9]+$", name)

  (valid1 | valid2) & not_number
}

#' Validate Completeness
#'
#' The function checks if all exogenous variables are declared.
#'
#' @param equations A character vector of parsed equations, one per element.
#' @inheritParams system_of_equations
#'
#' @return Logical. Returns `TRUE` if the equation is valid.
#' Throws an error with a specific message if any checks fail.
#' @keywords internal
validate_completeness <- function(equations, exogenous_variables) {
  # Check if all exogenous variables have been declared
  variables <- get_variables(equations)
  variables <- unlist(variables)

  get_base_variable <- function(var) {
    var <- trimws(var)
    if (grepl("^lag\\(", var)) {
      return(sub(
        "^lag\\s*\\(\\s*([a-zA-Z][a-zA-Z0-9_]*)\\s*,.*",
        "\\1", var
      ))
    } else if (grepl("\\.L\\(", var)) {
      return(sub("^(.*?)\\.L\\(.*", "\\1", var))
    } else {
      return(var)
    }
  }

  variables <- sapply(variables, get_base_variable)

  missing_variables <- setdiff(
    variables,
    c(
      "constant",
      get_endogenous_variables(equations),
      exogenous_variables
    )
  )
  # Variables in parentheses are used in weight calculation
  # Remove all variables in parentheses from missing
  missing_variables <-
    missing_variables[!grepl("^\\(.*\\)$", missing_variables)]
  # Remove prior syntax
  missing_variables <-
    missing_variables[!grepl("^\\{[0-9.,]*\\}", missing_variables)]
  # Remove lag
  missing_variables <- missing_variables[
    !grepl("\\.L\\(", missing_variables) &
      !grepl("^lag\\(", missing_variables)
  ]

  if (length(missing_variables) != 0) {
    cli::cli_abort(c(
      "Undeclared exogenous variables detected:",
      stats::setNames(missing_variables, rep("x", length(missing_variables)))
    ))
  }

  # Check if there are redundant exogenous variables
  redundant <- setdiff(
    exogenous_variables,
    variables
  )

  if (length(redundant) != 0) {
    cli::cli_abort(c(
      "Redundant exogenous variables detected:",
      stats::setNames(redundant, rep("x", length(redundant)))
    ))
  }
}

# Warn about equation-specific settings that estimate() does not use.
# build_settings() keeps only known keys, so anything else (a typo like
# `ndraw`, or an unsupported option like `dates`) would be dropped silently.
validate_equation_settings <- function(equation_settings, equations) {
  known <- c(
    names(get_default_gibbs_spec()),
    names(get_default_acceptance_prob())
  )
  lhs <- trimws(sub("(~|==).*$", "", equations))

  for (ix in seq_along(equation_settings)) {
    unknown <- setdiff(names(equation_settings[[ix]]), known)
    if (length(unknown) > 0) {
      eq <- lhs[[ix]]
      cli::cli_warn(c(
        "!" = "Unknown setting{cli::qty(unknown)}{?s} {.field {unknown}} in the equation for
        {.var {eq}} will be ignored.",
        "i" = "Supported settings are {.field {known}}."
      ))
    }
  }
  invisible(TRUE)
}

validate_priors <- function(equation) {
  parts <- unlist(strsplit(equation, "==|~"))
  dependent_variable <- trimws(parts[1])

  # Check if the dependent variable contains invalid characters
  if (grepl("[{}()]", dependent_variable)) {
    dependent_variable <- gsub("\\{", "{{", dependent_variable)
    dependent_variable <- gsub("\\}", "}}", dependent_variable)
    cli::cli_abort(c(
      "Invalid dependent variable.",
      "!" = paste0(
        "Dependent variable '", dependent_variable,
        "' must not include {{}} or ()."
      ),
      "i" = "Ensure the name is plain without special characters."
    ))
  }

  rhs <- if (length(parts) >= 2) parts[2] else ""

  # Every "{...}" on the right-hand side must contain exactly two
  # comma-separated numbers (mean, variance) -- the same format
  # extract_priors() itself parses, including a leading "-" and decimals
  # without a leading digit (e.g. "-.4"). Brace groups are matched directly
  # on the raw right-hand side (not via get_variables(), whose splitting
  # regex treats "-" as a term separator and would tear a negative-mean
  # prior like "{-0.4,0.1}" apart before it could ever be checked).
  # Anything that isn't exactly two such numbers -- wrong separator, missing
  # separator, extra values -- is rejected here with the offending brace
  # group shown verbatim, rather than left to silently coerce to NA further
  # down the pipeline.
  brace_groups <- regmatches(rhs, gregexpr("\\{[^}]*\\}", rhs))[[1]]
  number <- "-?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)"
  valid_prior_pattern <- paste0("^\\{", number, ",", number, "\\}$")

  invalid_format <- !grepl(valid_prior_pattern, brace_groups)
  # The second number is a variance (or the scale of the error term prior),
  # so it must be positive.
  variance <- suppressWarnings(
    as.numeric(sub("^\\{[^,]*,([^}]*)\\}$", "\\1", brace_groups))
  )
  invalid_variance <- !invalid_format & !(variance > 0)
  if (any(invalid_variance)) {
    invalid_groups <- brace_groups[invalid_variance]
    invalid_groups <- gsub("\\{", "{{", invalid_groups)
    invalid_groups <- gsub("\\}", "}}", invalid_groups)
    cli::cli_abort(c(
      "!" = "Prior variances must be positive:",
      "x" = invalid_groups
    ))
  }

  invalid_groups <- brace_groups[invalid_format]
  if (length(invalid_groups) > 0) {
    invalid_groups <- gsub("\\{", "{{", invalid_groups)
    invalid_groups <- gsub("\\}", "}}", invalid_groups)
    cli::cli_abort(c(
      "!" = "Invalid priors detected for these variables:",
      "x" = invalid_groups
    ))
  }
}

#' Validate the Priors Stored in a System of Equations
#'
#' `validate_priors()` checks the prior syntax in the equation strings when the
#' system is created. The priors can be changed afterwards in `sys_eq$priors`,
#' so this checks the stored priors again before they are used.
#'
#' @param sys_eq A `koma_seq` object.
#' @param call The environment from which the error is called.
#'
#' @return `TRUE` invisibly, or an error listing the invalid priors.
#' @keywords internal
validate_sys_eq_priors <- function(sys_eq, call = rlang::caller_env()) {
  equations <- sys_eq$equations
  priors <- sys_eq$priors

  if (!is.list(priors) || length(priors) != length(equations)) {
    cli::cli_abort(c(
      "!" = "{.code sys_eq$priors} must be a list with one entry per equation.",
      "i" = "Use an empty {.code list()} for equations without priors."
    ), call = call)
  }

  is_valid_prior <- function(prior) {
    length(prior) == 2 &&
      all(vapply(prior, function(value) {
        is.numeric(value) && length(value) == 1 && is.finite(value)
      }, logical(1))) &&
      prior[[2]] > 0
  }

  problems <- character(0)
  for (ix in seq_along(equations)) {
    priors_j <- priors[[ix]]
    if (length(priors_j) == 0) {
      next
    }
    eq <- split_eq(equations[ix])
    problem <- function(...) paste0(eq$lhs, ": ", ...)

    if (eq$op == "==") {
      problems <- c(problems, problem("identities cannot have priors."))
      next
    }
    prior_names <- names(priors_j)
    if (!is.list(priors_j) || is.null(prior_names) || any(!nzchar(prior_names))) {
      problems <- c(
        problems,
        problem("priors must be a list named by the terms they belong to.")
      )
      next
    }

    terms <- c(strsplit(eq$rhs, "+", fixed = TRUE)[[1]], "epsilon")
    unknown <- setdiff(prior_names, terms)
    if (length(unknown) > 0) {
      problems <- c(problems, problem(
        "no such term for prior ", paste(unknown, collapse = ", "), "."
      ))
    }
    duplicated_names <- unique(prior_names[duplicated(prior_names)])
    if (length(duplicated_names) > 0) {
      problems <- c(problems, problem(
        "more than one prior for ", paste(duplicated_names, collapse = ", "), "."
      ))
    }
    invalid <- unique(prior_names[!vapply(priors_j, is_valid_prior, logical(1))])
    invalid_coefficients <- setdiff(invalid, "epsilon")
    if (length(invalid_coefficients) > 0) {
      problems <- c(problems, problem(
        "prior for ", paste(invalid_coefficients, collapse = ", "),
        " must be list(mean, variance) with a positive variance."
      ))
    }
    if ("epsilon" %in% invalid) {
      problems <- c(problems, problem(
        "error-term prior (epsilon) must be list(df, scale) with a positive scale."
      ))
    }
  }

  if (length(problems) > 0) {
    problems <- gsub("([{}])", "\\1\\1", problems)
    cli::cli_abort(c(
      "!" = "Invalid priors in {.code sys_eq$priors}:",
      stats::setNames(problems, rep("x", length(problems))),
      "i" = "The error-term prior is named {.val epsilon}."
    ), call = call)
  }

  invisible(TRUE)
}

#' Validate Forecast Restrictions
#'
#' Checks the structure of user-supplied forecast restrictions before any
#' forecast draw is computed. Without this check, malformed restrictions only
#' fail inside the individual draws, where density forecasts catch the errors
#' per draw and report a misleading "All forecast draws failed".
#'
#' Restrictions for variables that are not endogenous are dropped with a single
#' warning.
#'
#' @param restrictions `NULL` or a named list. Each element is a list with
#' numeric `value` and `horizon` vectors of equal length.
#' @param endogenous_variables Character vector of endogenous variable names.
#' @param horizon Integer forecast horizon.
#' @param what Kind of entry named in messages, `"restriction"` or
#' `"adjustment"`.
#' @param call The environment from which the error is called.
#'
#' @return The restrictions without entries for non-endogenous variables.
#' @keywords internal
validate_restrictions <- function(restrictions, endogenous_variables, horizon,
                                  what = "restriction",
                                  call = rlang::caller_env()) {
  if (is.null(restrictions) || identical(restrictions, list())) {
    return(restrictions)
  }

  arg <- paste0(what, "s")
  if (!is.list(restrictions) || is.data.frame(restrictions)) {
    cli::cli_abort(c(
      "!" = "Invalid {.arg {arg}}:",
      "x" = "Must be {.code NULL} or a named list, not {.obj_type_friendly {restrictions}}."
    ), call = call)
  }

  variables <- names(restrictions)
  if (is.null(variables) || anyNA(variables) || any(variables == "")) {
    cli::cli_abort(c(
      "!" = "Invalid {.arg {arg}}:",
      "x" = "Every {what} must be named after an endogenous variable."
    ), call = call)
  }
  if (anyDuplicated(variables)) {
    cli::cli_abort(c(
      "!" = "Invalid {.arg {arg}}:",
      "x" = "Duplicate {arg} for {.val {unique(variables[duplicated(variables)])}}.",
      "i" = "Combine them into one entry with vectors for {.field value} and {.field horizon}."
    ), call = call)
  }

  for (variable in variables) {
    restriction <- restrictions[[variable]]
    if (!is.list(restriction) || !all(c("value", "horizon") %in% names(restriction))) {
      cli::cli_abort(c(
        "!" = "Invalid {what} for {.val {variable}}:",
        "x" = "Must be a list with elements {.field value} and {.field horizon}."
      ), call = call)
    }

    value <- restriction[["value"]]
    hx <- restriction[["horizon"]]
    if (!is.numeric(value) || !is.numeric(hx) ||
      length(value) == 0L || length(value) != length(hx)) {
      cli::cli_abort(c(
        "!" = "Invalid {what} for {.val {variable}}:",
        "x" = "{.field value} and {.field horizon} must be numeric vectors of the same, non-zero length."
      ), call = call)
    }
    if (any(!is.finite(value)) || any(!is.finite(hx))) {
      cli::cli_abort(c(
        "!" = "Invalid {what} for {.val {variable}}:",
        "x" = "{.field value} and {.field horizon} must not contain missing or infinite values."
      ), call = call)
    }
    if (any(hx != round(hx)) || any(hx < 1) || any(hx > horizon)) {
      cli::cli_abort(c(
        "!" = "Invalid {what} for {.val {variable}}:",
        "x" = "{.field horizon} must contain whole numbers between 1 and {horizon}."
      ), call = call)
    }
    if (anyDuplicated(hx)) {
      cli::cli_abort(c(
        "!" = "Invalid {what} for {.val {variable}}:",
        "x" = "{.field horizon} contains duplicates: {.val {unique(hx[duplicated(hx)])}}."
      ), call = call)
    }
  }

  unknown <- setdiff(variables, endogenous_variables)
  if (length(unknown)) {
    label <- paste0(toupper(substr(what, 1, 1)), substring(what, 2))
    cli::cli_warn(c(
      "x" = "{label}(s) for variable(s) {.val {unknown}} ignored: not found among endogenous variables.",
      "i" = "Please ensure all {what} names match endogenous variable names exactly. See ?forecast for details."
    ))
    restrictions <- restrictions[variables %in% endogenous_variables]
  }

  restrictions
}

#' Validate Forecast Adjustments
#'
#' Checks residual adjustments before any forecast draw is computed and
#' expands decaying adjustments, `list(value = , decay = )`, to one value per
#' forecast period from their start (`horizon`, default 1) to the end of the
#' forecast. The result has the form of restrictions and is checked by
#' [validate_restrictions()].
#'
#' @param adjustments `NULL` or a named list. Each element is either a list
#' with numeric `value` and `horizon` vectors of equal length, or a list with
#' a single `value`, a `decay` between 0 and 1 and optionally a single start
#' `horizon`. Instead of `value`, a decaying adjustment can have
#' `init = "last"`; it is only checked here, the value is set by
#' [check_last_residuals()] and `last_residuals()`.
#' @param identities Character vector of identity names. Identities cannot be
#' adjusted.
#' @inheritParams validate_restrictions
#'
#' @return The adjustments with `horizon` and `value` for every entry, without
#' entries for non-endogenous variables.
#' @keywords internal
validate_adjustments <- function(adjustments, endogenous_variables, identities,
                                 horizon, call = rlang::caller_env()) {
  if (is.null(adjustments) || identical(adjustments, list())) {
    return(adjustments)
  }

  if (is.list(adjustments) && !is.data.frame(adjustments)) {
    on_identity <- intersect(names(adjustments), identities)
    if (length(on_identity)) {
      cli::cli_abort(c(
        "!" = "Invalid {.arg adjustments}:",
        "x" = "Identities cannot be adjusted: {.val {on_identity}}.",
        "i" = "Adjust the components of the identity instead."
      ), call = call)
    }

    for (i in seq_along(adjustments)) {
      variable <- names(adjustments)[i]
      adjustment <- adjustments[[i]]
      if (!is.list(adjustment)) {
        next
      }
      abort <- function(message) {
        cli::cli_abort(c(
          "!" = "Invalid adjustment for {.val {variable}}:",
          "x" = message
        ), call = call, .envir = parent.frame())
      }

      unknown <- setdiff(names(adjustment), c("value", "horizon", "decay", "init"))
      if (length(unknown)) {
        abort("Unknown element(s) {.field {unknown}}; use {.field value}, {.field horizon}, {.field decay} and {.field init}.")
      }
      init <- adjustment[["init"]]
      if (!is.null(init)) {
        if (!identical(init, "last")) {
          abort("{.field init} must be {.val last}.")
        }
        if (!is.null(adjustment[["value"]])) {
          abort("Give either {.field init} or {.field value}, not both.")
        }
        if (is.null(adjustment[["decay"]])) {
          abort("{.field init} needs a {.field decay}; use {.code decay = 1} to keep the residual over the forecast.")
        }
        # The residual is only known once the data up to the forecast are
        # prepared, see last_residuals(); until then, check with a placeholder.
        adjustment[["value"]] <- 0
      }
      if (is.null(adjustment[["decay"]])) {
        next
      }

      value <- adjustment[["value"]]
      decay <- adjustment[["decay"]]
      start <- adjustment[["horizon"]]
      if (is.null(start)) {
        start <- 1
      }
      if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) {
        abort("A decaying adjustment needs a single, finite {.field value}.")
      }
      if (!is.numeric(decay) || length(decay) != 1L || !isTRUE(decay >= 0 && decay <= 1)) {
        abort("{.field decay} must be a single number between 0 and 1.")
      }
      if (!is.numeric(start) || length(start) != 1L) {
        abort("A decaying adjustment needs a single start {.field horizon}.")
      }
      if (!isTRUE(start == round(start) && start >= 1 && start <= horizon)) {
        abort("{.field horizon} must be a whole number between 1 and {horizon}.")
      }

      hx <- seq.int(start, horizon)
      adjustments[[i]] <- list(
        horizon = hx,
        value = value * decay^(hx - start)
      )
    }
  }

  validate_restrictions(
    adjustments, endogenous_variables, horizon,
    what = "adjustment", call = call
  )
}
