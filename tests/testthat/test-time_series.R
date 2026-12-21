test_that("koma_ts class operations", {
  # object of class koma_ts with no additional attributes
  v <- ets(data = 1:10, start = c(2019, 1), frequency = 4)
  print(v)

  w <- ets(
    data = 1:10, start = c(2019, 1), frequency = 4,
    series_type = "level", value_type = "real", method = "diff_log"
  )
  print(w)

  ts_obj <- stats::ts(1:10, start = c(2019, 1), frequency = 4)

  x <- as_ets(
    ts_obj,
    series_type = "level",
    value_type = "real",
    method = "diff_log"
  )

  expect_equal(w, x)
  expect_output(print(x), "<koma_ts>")
  expect_output(print(x), "attributes:")
  expect_output(print(x), "series_type")
  expect_equal(format(x), format(ts_obj))

  w1 <- stats::window(x, start = c(2019, 4))
  expect_equal(stats::start(w1), c(2019, 4))

  w2 <- stats::window(x, start = 2018, extend = TRUE)
  expect_equal(stats::start(w2), c(2018, 1))

  w2 <- stats::window(rate(x), start = 2018, extend = TRUE)
  expect_equal(attr(w2, "tsp"), c(2018, 2021.25, 4))
  expect_equal(attr(w2, "anker"), c(1, 2019))
  expect_equal(level(w2), x)

  w3 <- na.omit(window(x, start = 2018, extend = TRUE))
  expect_equal(stats::start(w3), c(2019, 1))

  w4 <- tempdisagg::ta(x, conversion = "sum", to = "annual")
  expected_w4 <- ets(c(10, 26),
    start = 2019, frequency = 1,
    series_type = "level", value_type = "real", method = "diff_log"
  )
  expect_equal(w4, expected_w4)

  w5 <- stats::window(rate(x), start = 2020)
  expect_equal(attr(w5, "tsp"), c(2020, 2021.25, 4))
  expect_equal(attr(w5, "anker"), c(4, 2019.75))

  w6 <- lag(rate(x))
  expect_equal(attr(w6, "tsp"), c(2019, 2021, 4))
  expect_equal(attr(w6, "anker"), c(1, 2018.75))

  w7 <- lag(rate(x), k = -1)
  expect_equal(attr(w7, "tsp"), c(2019.5, 2021.5, 4))
  expect_equal(attr(w7, "anker"), c(1, 2019.25))

  w8 <- lag(rate(x), -1)
  expect_equal(w8, w7)

  expect_silent(log(x))
  expect_silent(diff(x))
  expect_silent(100 * x)
  expect_silent(x * 100)
  expect_silent(x[1:2])
  expect_silent(x[3:5])
  expect_silent(x[4:3])
  expect_silent(x / x)
  expect_silent(x * x)
  expect_silent(x + x)
  expect_silent(x - x)

  y_ts_obj <- stats::ts(1:12, start = c(2020, 1), frequency = 4)
  y <- as_ets(
    y_ts_obj,
    series_type = "level", value_type = "real", method = "diff_log"
  )

  expect_silent(x + y)
  mixed_sum <- suppressWarnings(x + ts_obj)
  expect_true(is_ets(mixed_sum))
  expect_equal(as.numeric(mixed_sum), as.numeric(ts_obj + ts_obj))
  expect_silent(ts_obj + y_ts_obj)

  r1 <- rate(
    as_ets(
      ts_obj,
      series_type = "level",
      value_type = "nominal",
      method = "percentage"
    )
  )
  expect_equal(attr(r1, "series_type"), "rate")

  r2 <- rate(
    as_ets(ts_obj,
      series_type = "level",
      value_type = "nominal",
      method = "diff_log"
    )
  )
  expect_equal(attr(r2, "series_type"), "rate")

  # rate preserved
  r3 <- rate(
    as_ets(
      ts_obj,
      series_type = "rate", value_type = "real", method = "percentage"
    )
  )
  expect_equal(attr(r3, "series_type"), "rate")

  expr <- expression(diff(x) / stats::lag(x, -1) * 100)
  ts_obj_expr <- as_ets(
    ts_obj,
    series_type = "level",
    value_type = "real",
    method = expr
  )

  expect_equal(attr(ts_obj_expr, "method"), expr)

  r4 <- rate(ts_obj_expr)
  expect_equal(attr(r4, "series_type"), "rate")

  # rate calculation with NAs on edge
  r5 <- rate(
    ets(
      data = c(NA, NA, NA, 1:10), start = c(2019, 1), frequency = 4,
      series_type = "level", value_type = "real", method = "percentage"
    )
  )


  # test stats::as.ts conversion
  ts_conv <- stats::as.ts(
    as_ets(
      ts_obj,
      series_type = "rate", value_type = "real", method = "percentage"
    )
  )
  expect_true(stats::is.ts(ts_conv))

  # arguments in ... must be used
  expect_error(stats::as.ts(r5, unused = TRUE))

  # test as.matrix conversion
  mat_conv <- as.matrix(
    as_ets(
      ts_obj,
      series_type = "rate", value_type = "real", method = "percentage"
    )
  )

  expect_true(is.matrix(mat_conv))
})

test_that("operations keep the koma_ts class of series without attributes", {
  uni <- stats::ts(1:8, start = c(2020, 1), frequency = 4)
  multi <- stats::ts(matrix(1:8, ncol = 2), start = c(2020, 1), frequency = 4)

  operations <- list(
    add_scalar = function(x) x + 1,
    scalar_first = function(x) 100 * x,
    add_series = function(x) x + x,
    negate = function(x) -x,
    compare = function(x) x > 2,
    diff = function(x) diff(x),
    lag = function(x) stats::lag(x, -1),
    window = function(x) stats::window(x, start = c(2020, 2)),
    na_omit = function(x) stats::na.omit(x),
    cumsum = function(x) cumsum(x),
    cumprod = function(x) cumprod(x),
    ta = function(x) tempdisagg::ta(x, conversion = "sum", to = "annual")
  )

  for (name in names(operations)) {
    for (plain in list(uni, multi)) {
      result <- operations[[name]](as_ets(plain))
      expect_true(is_ets(result), info = name)
      # the values are those of the plain series
      expect_equal(
        as.numeric(result), as.numeric(operations[[name]](plain)),
        info = name
      )
      expect_length(get_custom_attributes(result), 0)
    }
  }
})

test_that("selecting columns keeps the class and the attributes of the series", {
  values <- matrix(
    c(NA, 2:12),
    ncol = 3, dimnames = list(NULL, c("a", "b", "c"))
  )
  series <- function(data, ...) {
    ets(data, start = c(2020, 1), frequency = 4, ...)
  }
  growth <- expression(diff(x))
  x <- series(
    values,
    series_type = c("level", "rate", "level"),
    method = list("diff_log", growth, "none")
  )

  # one column, by name and by position
  a <- series(values[, "a"], series_type = "level", method = "diff_log")
  b <- series(values[, "b"], series_type = "rate", method = growth)
  expect_identical(x[, "a"], a)
  expect_identical(x[, 1], a)
  expect_identical(x[, "b"], b)
  expect_identical(x[, 2], b)

  # one column, as a matrix
  expect_identical(
    x[, "b", drop = FALSE],
    series(
      values[, "b", drop = FALSE],
      series_type = "rate", method = growth
    )
  )

  # several columns, in the order selected
  ca <- series(
    values[, c("c", "a")],
    series_type = c("level", "level"), method = list("none", "diff_log")
  )
  expect_identical(x[, c("c", "a")], ca)
  expect_identical(x[, c(3, 1)], ca)
  bc <- series(
    values[, c("b", "c")],
    series_type = c("rate", "level"), method = list(growth, "none")
  )
  expect_identical(x[, -1], bc)
  expect_identical(x[, c(FALSE, TRUE, TRUE)], bc)

  # all columns
  expect_identical(x[, ], x)
})

test_that("rate() and level() work on a selected column", {
  values <- matrix(1:8, ncol = 2, dimnames = list(NULL, c("a", "b")))
  x <- ets(
    values,
    start = c(2020, 1), frequency = 4,
    series_type = "level", method = "diff_log"
  )
  a <- ets(
    values[, "a"],
    start = c(2020, 1), frequency = 4,
    series_type = "level", method = "diff_log"
  )

  expect_identical(rate(x[, "a"]), rate(a))
  expect_identical(level(x[, "a"]), level(a))
})

test_that("selecting columns keeps the class of series without attributes", {
  plain <- stats::ts(
    matrix(1:8, ncol = 2, dimnames = list(NULL, c("a", "b"))),
    start = c(2020, 1), frequency = 4
  )
  x <- as_ets(plain)

  expect_identical(x[, "a"], as_ets(plain[, "a"]))
  expect_identical(x[, 2:1], as_ets(plain[, 2:1]))
  expect_identical(x[, "a", drop = FALSE], as_ets(plain[, "a", drop = FALSE]))
})

test_that("selecting columns and as_list() keep custom attributes", {
  flag <- function(x) stats::ts(x, start = c(2020, 1), frequency = 4)
  series <- function(data, ...) {
    ets(data, start = c(2020, 1), frequency = 4, ...)
  }
  a <- series(
    1:4,
    unit = "CHF", anker = c(1, 2019.75),
    flag = flag(c(TRUE, FALSE, TRUE, TRUE)), meta = list(id = 1, source = "x")
  )
  b <- series(
    5:8,
    unit = "EUR", anker = c(3, 2019.75),
    flag = flag(c(FALSE, FALSE, TRUE, TRUE)), meta = list(id = 2, source = "y")
  )
  x <- as_mets(list(a = a, b = b))

  expect_identical(x[, "a"], a)
  expect_identical(x[, "b"], b)
  expect_identical(x[, c("b", "a")], as_mets(list(b = b, a = a)))
  expect_identical(as_list(x), list(a = a, b = b))

  # an attribute that is not stored per series is kept as it is
  attr(x, "note") <- c("p", "q", "r")
  attr(x, "ets_attributes") <- c(attr(x, "ets_attributes"), "note")
  expect_identical(attr(x[, "b"], "note"), c("p", "q", "r"))
  expect_identical(attr(as_list(x)$b, "note"), c("p", "q", "r"))

  # the attributes of a single series are not stored per series
  one <- series(matrix(1:4, ncol = 1), anker = c(1, 2019.75))
  expect_identical(attr(one[, 1], "anker"), c(1, 2019.75))
})

test_that("as_list() applies the na_omit policy of an attribute", {
  withr::defer(reset_koma_attr_policy("flag"))
  set_koma_attr_policy(
    "flag",
    na_omit = function(value, attr, template = NULL, ...) {
      align_koma_attr(value, template = template)
    }
  )
  flag <- stats::ts(
    c(TRUE, FALSE, TRUE, TRUE),
    start = c(2020, 1), frequency = 4
  )
  x <- ets(
    matrix(c(NA, 2:8), ncol = 2, dimnames = list(NULL, c("a", "b"))),
    start = c(2020, 1), frequency = 4, flag = list(flag, flag)
  )

  expect_identical(
    attr(as_list(x)$a, "flag"), stats::window(flag, start = c(2020, 2))
  )
  expect_identical(attr(as_list(x)$b, "flag"), flag)
})

test_that("selecting rows or elements gives the same result as for ts", {
  plain <- stats::ts(
    matrix(1:8, ncol = 2, dimnames = list(NULL, c("a", "b"))),
    start = c(2020, 1), frequency = 4
  )
  x <- as_ets(plain, series_type = "level", method = "diff_log")

  expect_identical(x[1:2, ], plain[1:2, ])
  expect_identical(x[1:2, "a"], plain[1:2, "a"])
  expect_identical(x[2, 1], plain[2, 1])
  expect_identical(x[1:4], plain[1:4])
  expect_identical(x[x > 2], plain[plain > 2])

  uni <- as_ets(plain[, "a"], series_type = "level", method = "diff_log")
  expect_identical(uni[1:3], plain[, "a"][1:3])
})

test_that("lm() takes a koma_ts as response", {
  plain <- stats::ts(
    cbind(a = c(2, 4, 5, 4, 6, 9), b = c(1, 2, 3, 5, 4, 6)),
    start = c(2020, 1), frequency = 4
  )
  x <- as_ets(plain,
    series_type = c("level", "rate"), method = c("diff_log", "none")
  )
  uni <- as_ets(plain[, "a"], series_type = "level", method = "diff_log")
  regressor <- c(1, 3, 2, 5, 4, 6)

  expected <- stats::lm(plain[, "a"] ~ regressor)
  for (response in list(uni, x[, "a"])) {
    fit <- stats::lm(response ~ regressor)
    expect_equal(stats::coef(fit), stats::coef(expected))
    expect_equal(as.numeric(stats::fitted(fit)), as.numeric(stats::fitted(expected)))
    expect_equal(as.numeric(stats::resid(fit)), as.numeric(stats::resid(expected)))
  }
})

test_that("operations on fitted values and residuals of lm() return plain values", {
  plain <- stats::ts(c(2, 4, 5, 4, 6, 9), start = c(2020, 1), frequency = 4)
  response <- as_ets(plain, series_type = "level", method = "diff_log")
  regressor <- c(1, 3, 2, 5, 4, 6)

  fit <- stats::lm(response ~ regressor)
  expected <- stats::lm(plain ~ regressor)
  for (extract in list(stats::fitted, stats::resid)) {
    expect_equal(
      as.numeric(diff(extract(fit))), as.numeric(diff(extract(expected)))
    )
    expect_equal(
      as.numeric(stats::na.omit(extract(fit))),
      as.numeric(stats::na.omit(extract(expected)))
    )
    # without time information, there is no time series to rebuild
    for (accumulate in list(cumsum, cumprod)) {
      result <- accumulate(extract(fit))
      expect_false(is_ets(result))
      expect_false(stats::is.ts(result))
      expect_equal(as.numeric(result), as.numeric(accumulate(extract(expected))))
    }
  }
})

test_that("get_koma_attr_policy returns NULL when nothing is registered", {
  withr::defer(reset_koma_attr_policy("unregistered_attr_xyz"))

  expect_null(get_koma_attr_policy("unregistered_attr_xyz"))
})

test_that("get_koma_attr_policy returns the handlers passed to set_koma_attr_policy", {
  withr::defer(reset_koma_attr_policy("test_attr_get"))

  merge_fn <- function(left, right, attr, op = NULL, template = NULL) NA
  lag_fn <- function(value, attr, template = NULL, ...) value

  set_koma_attr_policy("test_attr_get", merge = merge_fn, lag = lag_fn)

  policy <- get_koma_attr_policy("test_attr_get")
  expect_identical(policy$merge, merge_fn)
  expect_identical(policy$lag, lag_fn)
  expect_null(policy$window)
  expect_null(policy$na_omit)
})

test_that("reset_koma_attr_policy removes a single registered policy", {
  set_koma_attr_policy(
    "test_attr_reset_single",
    merge = function(left, right, attr, op = NULL, template = NULL) NA
  )
  expect_false(is.null(get_koma_attr_policy("test_attr_reset_single")))

  removed <- reset_koma_attr_policy("test_attr_reset_single")

  expect_null(get_koma_attr_policy("test_attr_reset_single"))
  expect_false(is.null(removed$merge))
})

test_that("reset_koma_attr_policy(NULL) removes every registered policy", {
  set_koma_attr_policy(
    "test_attr_reset_all_1",
    merge = function(left, right, attr, op = NULL, template = NULL) NA
  )
  set_koma_attr_policy(
    "test_attr_reset_all_2",
    merge = function(left, right, attr, op = NULL, template = NULL) NA
  )

  reset_koma_attr_policy()

  expect_null(get_koma_attr_policy("test_attr_reset_all_1"))
  expect_null(get_koma_attr_policy("test_attr_reset_all_2"))
})

test_that("resetting a policy restores the default merge behavior", {
  withr::defer(reset_koma_attr_policy("anker"))

  base <- ets(
    1:4,
    start = c(2020, 1),
    frequency = 4,
    series_type = "level",
    method = "none",
    anker = c(100, 2019.75)
  )
  mismatched <- ets(
    4:1,
    start = c(2020, 1),
    frequency = 4,
    series_type = "level",
    method = "none",
    anker = c(50, 2019.75)
  )

  expect_error(base + mismatched, "Cannot merge")

  set_koma_attr_policy(
    "anker",
    merge = function(left, right, attr, op = NULL, template = NULL) NA
  )
  expect_no_error(base + mismatched)

  reset_koma_attr_policy("anker")

  expect_error(base + mismatched, "Cannot merge")
})

test_that("koma_ts supports user-defined metadata policies", {
  withr::defer(reset_koma_attr_policy("aligned_flag"))

  set_koma_attr_policy(
    "aligned_flag",
    merge = function(left, right, attr, op = NULL, template = NULL) {
      left_aligned <- if (is.null(left)) NULL else align_koma_attr(left, attr, template)
      right_aligned <- if (is.null(right)) NULL else align_koma_attr(right, attr, template)

      if (is.null(left_aligned)) {
        return(right_aligned)
      }
      if (is.null(right_aligned)) {
        return(left_aligned)
      }

      left_vals <- as.logical(left_aligned)
      right_vals <- as.logical(right_aligned)
      left_vals[is.na(left_vals)] <- FALSE
      right_vals[is.na(right_vals)] <- FALSE

      stats::ts(
        left_vals | right_vals,
        start = stats::start(template),
        frequency = stats::frequency(template)
      )
    },
    lag = function(value, attr, template = NULL, ...) {
      stats::lag(value, ...)
    },
    window = function(value, attr, template = NULL, ...) {
      stats::window(value, ...)
    },
    na_omit = function(value, attr, template = NULL, ...) {
      stats::na.omit(value)
    }
  )

  base <- ets(
    1:6,
    start = c(2020, 1),
    frequency = 4,
    series_type = "level",
    method = "none",
    aligned_flag = stats::ts(c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE),
      start = c(2020, 1), frequency = 4
    )
  )
  shifted <- ets(
    6:1,
    start = c(2020, 1),
    frequency = 4,
    series_type = "level",
    method = "none",
    aligned_flag = stats::ts(c(TRUE, TRUE, FALSE, FALSE),
      start = c(2020, 3), frequency = 4
    )
  )

  aligned <- align_koma_attr(shifted, "aligned_flag", base)
  expect_true(stats::is.ts(aligned))
  expect_equal(as.logical(aligned), c(NA, NA, TRUE, TRUE, FALSE, FALSE))

  merged <- base + shifted
  expect_true(is_ets(merged))
  expect_equal(
    as.logical(attr(merged, "aligned_flag")),
    c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE)
  )

  lagged <- lag(base, k = -1)
  expect_equal(attr(lagged, "aligned_flag"), stats::lag(attr(base, "aligned_flag"), -1))

  windowed <- window(base, start = c(2020, 2), end = c(2021, 1))
  expect_equal(
    attr(windowed, "aligned_flag"),
    stats::window(attr(base, "aligned_flag"), start = c(2020, 2), end = c(2021, 1))
  )

  plain <- strip_koma_attrs(base)
  restored <- restore_koma_attrs(plain, get_custom_attributes(base))
  expect_true(is_ets(restored))
  expect_equal(attr(restored, "aligned_flag"), attr(base, "aligned_flag"))
})

test_that("ets as ets", {
  # ts
  x <- ets(1:10, start = c(2019, 1), frequency = 4, series_type = "level")

  y <- as_ets(x, series_type = "rate", value_type = "real", method = "percentage")

  expected_attr <- list(
    tsp = c(2019, 2021.25, 4),
    class = c("koma_ts", "ts"),
    series_type = "rate",
    ets_attributes = c("series_type", "value_type", "method"),
    value_type = "real",
    method = "percentage"
  )
  expect_equal(attributes(y), expected_attr)

  # mts
  x <- ets(
    data = matrix(1:10, ncol = 2),
    start = c(2019, 1), frequency = 4,
    series_type = "level", value_type = "nominal", method = "percentage"
  )

  y <- as_ets(x, series_type = "rate", value_type = "real", method = "percentage")

  expected_attr <- list(
    dim = c(5L, 2L),
    tsp = c(2019, 2020, 4),
    class = c("koma_ts", "mts", "ts", "matrix", "array"),
    series_type = list("rate", "rate"),
    value_type = list("real", "real"),
    method = list("percentage", "percentage"),
    ets_attributes = c("series_type", "value_type", "method"),
    dimnames = list(NULL, c("Series 1", "Series 2"))
  )
  expect_equal(attributes(y), expected_attr)
})

test_that("ets and as_ets reject invalid series_type and method", {
  ts_obj <- stats::ts(1:4, start = c(2020, 1), frequency = 4)
  mts_obj <- stats::ts(matrix(1:8, ncol = 2), start = c(2020, 1), frequency = 4)

  expect_error(ets(1:4, series_type = "levels"), "series_type.*levels")
  expect_error(ets(1:4, method = "difflog"), "method.*difflog")
  expect_error(as_ets(ts_obj, series_type = "levels"), "series_type.*levels")
  expect_error(as_ets(ts_obj, method = "difflog"), "method.*difflog")

  # a single series takes a single value
  expect_error(as_ets(ts_obj, series_type = c("level", "rate")), "series_type")
  expect_error(as_ets(ts_obj, method = NA), "method")

  # every series of a multivariate series is checked
  expect_error(as_ets(mts_obj, series_type = "levels"), "series_type.*levels")
  expect_error(
    as_ets(mts_obj, method = c("percentage", "difflog")), "method.*difflog"
  )
})

test_that("ets and as_ets accept all valid series_type and method values", {
  ts_obj <- stats::ts(1:4, start = c(2020, 1), frequency = 4)
  mts_obj <- stats::ts(matrix(1:8, ncol = 2), start = c(2020, 1), frequency = 4)
  expr <- expression(diff(x))

  for (type in c("level", "rate")) {
    expect_equal(attr(as_ets(ts_obj, series_type = type), "series_type"), type)
  }
  for (method in c("percentage", "diff_log", "none")) {
    expect_equal(attr(as_ets(ts_obj, method = method), "method"), method)
  }
  expect_equal(attr(as_ets(ts_obj, method = expr), "method"), expr)
  expect_null(attr(as_ets(ts_obj, method = NULL), "method"))

  x <- as_ets(
    mts_obj,
    series_type = c("level", "rate"), method = list("none", expr)
  )
  expect_equal(attr(x, "series_type"), c("level", "rate"))
  expect_equal(attr(x, "method"), list("none", expr))
  expect_equal(attr(as_ets(mts_obj, method = expr), "method"), list(expr, expr))
})

test_that("ets and as_ets take a single value given as a list", {
  ts_obj <- stats::ts(1:4, start = c(2020, 1), frequency = 4)
  mts_obj <- stats::ts(matrix(1:8, ncol = 2), start = c(2020, 1), frequency = 4)
  expr <- expression(diff(x))

  expect_identical(
    as_ets(ts_obj, series_type = list("level"), method = list("none")),
    as_ets(ts_obj, series_type = "level", method = "none")
  )
  expect_identical(
    as_ets(mts_obj, series_type = list("level"), method = list("none")),
    as_ets(mts_obj, series_type = "level", method = "none")
  )
  expect_identical(
    as_ets(mts_obj, method = list(expr)),
    as_ets(mts_obj, method = expr)
  )
})

test_that("ts rate and level", {
  # Create a multivariate time series in growth rate form
  ts_obj <- stats::ts(c(2, -1, 3, -2), frequency = 4, start = c(2019, 1))
  x <- as_ets(
    ts_obj,
    series_type = "rate", value_type = "real", method = "percentage"
  )

  y <- level(x)

  # arguments in ... must be used
  expect_error(rate(y, unused = TRUE))
  expect_error(level(x, unused = TRUE))

  # Manually compute the expected level form
  expected_y <- c(
    100,
    100 * 1.02,
    100 * 1.02 * 0.99,
    100 * 1.02 * 0.99 * 1.03,
    100 * 1.02 * 0.99 * 1.03 * 0.98
  )

  expect_true(inherits(y, "koma_ts"))
  expect_equal(as.vector(y), expected_y)

  ts_obj_2 <- stats::ts(
    c(100, 102, 101, 99, 104),
    start = c(2019, 1), frequency = 4
  )
  x_2 <- as_ets(
    ts_obj_2,
    series_type = "level", value_type = "real", method = "diff_log"
  )
  y_2 <- rate(x_2)
  expected_attr_y_2 <- list(
    tsp = c(2019.25, 2020, 4),
    class = c("koma_ts", "ts"),
    series_type = "rate",
    value_type = "real",
    method = "diff_log",
    ets_attributes = c("series_type", "value_type", "method", "anker"),
    anker = c(100, 2019)
  )
  expect_equal(attributes(y_2), expected_attr_y_2)
  # unchanged attributes when converting rate to rate
  expect_equal(attributes(rate(y_2)), expected_attr_y_2)

  expect_equal(level(y_2), x_2)

  ts_obj_3 <- 3000 * stats::ts(
    c(100, 102, 101, 99, 104),
    start = c(2019, 1), frequency = 4
  )
  x_3 <- as_ets(
    ts_obj_3,
    series_type = "level", value_type = "real", method = "diff_log"
  )
  y_3 <- rate(x_3)
  expect_equal(level(y_3), x_3)

  # ts already in level stays level
  x_4 <- as_ets(
    ts_obj_3,
    series_type = "level", value_type = "nominal", method = "percentage"
  )
  y_4 <- level(x_4)
  expect_equal(x_4, y_4)

  # ts level with 0 at end
  ts_obj_4 <- stats::ts(c(100, 101, 103, 102, 0, 0, 0),
    frequency = 4, start = c(2019, 1)
  )
  x_5 <- as_ets(
    ts_obj_4,
    series_type = "level", value_type = "real", method = "percentage"
  )

  y_5 <- rate(x_5)

  expect_equal(x_5, level(y_5))

  # method is expression
  x_6 <- as_ets(
    ts_obj,
    series_type = "rate", method = expression(x)
  )

  y_6 <- level(x_6)
  expect_equal(c(y_6), c(x_6))
  expect_equal(stats::time(y_6), stats::time(x_6))
  # because there is no conversion, there can't be an anker
  # providing anker is users responisbility when working with a custom method
  expect_true(is.null(attr(x_6, "anker")))
  expect_true(is.null(attr(y_6, "anker")))


  y_7 <- ets(c(
    100, 99, 101, 102, 103, 101, 104, 106, 105, 104, 107, 108, 109, 108
  ), start = c(2019, 1), frequency = 4, method = "diff_log", series_type = "level")

  rate(y_7)

  y_7_a <- tempdisagg::ta(y_7, conversion = "sum", to = "annual")
  rate(y_7_a)
})

test_that("pass expression as method for level or rate calculations", {
  ts_obj <- stats::ts(c(2, -1, 3, -2), frequency = 4, start = c(2019, 1))
  # example as to expression that can be provided
  # needs to handle cases when series type rate or level
  log_transform <- function(x) {
    type <- attr(x, "series_type")
    epsilon <- 1e-9 # Small number to replace zeros

    if (type == "level") {
      x <- ifelse(x == 0, epsilon, x)
      out <- diff(log(x)) * 100
      new_type <- "rate"
    } else if (type == "rate") {
      out <- exp(cumsum(x / 100)) * 100

      out <- ets(
        c(100, out),
        end = stats::end(out),
        frequency = stats::frequency(out)
      )
      new_type <- "level"
    }

    attributes(out) <- c(attributes(out), get_custom_attributes(x))
    attr(out, "series_type") <- new_type

    out
  }

  # make function available globally for test env
  assign("log_transform", log_transform, envir = .GlobalEnv)

  x_7 <- as_ets(
    ts_obj,
    series_type = "rate", method = expression(log_transform(x))
  )
  y_7 <- level(x_7)
  expect_equal(y_7, log_transform(x_7))
  expect_equal(c(rate(y_7)), c(x_7))
})

test_that("mets", {
  # create mets
  w <- ets(
    matrix(c(100, 102, 104, 99, 98, 101, 104, 105, 99, 100), ncol = 2),
    start = c(2020, 4), frequency = 4,
    series_type = "level", value_type = "real", method = "percentage",
    bla = "x"
  )
  print(w)

  # create mets with as_ets
  mts_obj <- stats::ts(
    matrix(c(100, 102, 104, 99, 98, 101, 104, 105, 99, 100), ncol = 2),
    start = c(2020, 4), frequency = 4
  )
  x <- as_ets(
    mts_obj,
    series_type = "level", value_type = "real", method = "percentage",
    bla = "x"
  )

  expect_equal(w, x)

  # operations
  print(x)
  format(x)
  window(x, start = c(2021, 3))
  tempdisagg::ta(x, conversion = "sum", to = "annual")
  expect_silent(x + x)
  expect_silent(x - x)
  expect_silent(x * x)
  expect_silent(x / x)

  # convert mets to list
  x_ls <- as_list(x)
  print(x_ls)

  expected_x_attr <-
    list(
      tsp = c(2020.75, 2021.75, 4),
      class = c("koma_ts", "ts"),
      series_type = "level", value_type = "real", method = "percentage",
      bla = "x",
      ets_attributes = c("series_type", "value_type", "method", "bla")
    )
  expect_identical(attributes(x_ls[[1]]), expected_x_attr)

  x_mets <- as_mets(x_ls)
  expect_identical(x, x_mets)

  # arguments in ... must be used
  expect_error(as_mets(x_ls, unused = TRUE))

  x_2 <- rate(x)
  x_3 <- level(x_2)
  expect_equal(x, x_3)

  x_els <- append(
    x_ls,
    list(`Series 3` = ets(c(100, 102, 99, 98, 100),
      start = c(2021, 1), frequency = 4,
      series_type = "level", method = expression(x)
    ))
  )

  # value_type missing in Series 3
  expect_error(as_mets(x_els), "Provide the same attributes")

  # when using expressions user needs to provide / ensure correct attributes
  x_els <- append(
    x_ls,
    list(`Series 3` = ets(c(100, 102, 99, 98, 100),
      start = c(2021, 1), frequency = 4,
      series_type = "level", value_type = "real",
      method = expression({
        out <- x
        attr(out, "anker") <- NA
        attr(out, "ets_attributes") <- c(attr(out, "ets_attributes"), "anker")
        out
      }),
      bla = 1
    ))
  )

  x_emets <- as_mets(x_els)
  expect_equal(as_list(rate(x_emets)), rate(x_els))

  # preserve types of series attributes
  expect_type(attr(x_emets, "bla")[[1]], "character")
  expect_type(attr(x_emets, "bla")[[3]], "double")

  # to list of ets
  y <- as_list(x)
  # rate works on list of ets
  y_2 <- rate(y)
  y_3 <- level(y_2)
  expect_equal(y, y_3)

  expect_error(ets(
    mts_obj,
    series_type = c("level", "rate", "level"),
    value_type = c("nominal", "nominal"),
    method = "percentage"
  ), "level")

  #
  x_emets
  x_annual <- tempdisagg::ta(x_emets, conversion = "sum", to = "annual")
  expect_s3_class(x_annual, "koma_ts")
})

test_that("as_list.mts throws error", {
  x <- ets(
    matrix(c(100, 102, 104, 99, 98, 101, 104, 105, NA, 100), ncol = 2),
    start = c(2020, 4), frequency = 4,
    series_type = "level", value_type = "real", method = "percentage",
    bla = "x"
  )

  expect_error(as_list(x), "Failed to process column Series 2")

  x <- stats::ts(
    matrix(c(100, 102, 104, 99, 98, 101, 104, 105), ncol = 2),
    start = c(2020, 4), frequency = 4
  )

  # type mismatch
  expect_error(as_list(x), "must be of type")
})

test_that("rate.list throws error", {
  x <- list(
    ts1 = ets(c(100, 102, 104, 99, 98),
      start = c(2020, 4), frequency = 4,
      series_type = "level", value_type = "real", method = "percentage"
    ),
    ts2 = ets(c(100, 102, 104, 99, 98, 101, 104, 105, NA, 100),
      start = c(2020, 4), frequency = 4,
      series_type = "level", value_type = "real", method = "percentage"
    )
  )

  expect_error(rate(x), "Rate calculation failed for element: ts2")
})

test_that("level.list throws error", {
  x <- list(
    ts1 = ets(c(0, 2, 4, -5, -1),
      start = c(2020, 4), frequency = 4,
      series_type = "rate", value_type = "real", method = "percentage"
    ),
    ts2 = ets(c(4, 1, NA, -5),
      start = c(2020, 4), frequency = 4,
      series_type = "rate", value_type = "real", method = "percentage"
    )
  )

  expect_error(level(x), "Level calculation failed for element")
})

test_that("concatenate koma time series", {
  ## concat.ts
  x <- ets(
    data = 1:10, start = c(2019, 1), frequency = 4, series_type = "level"
  )
  y <- ets(
    data = 11:20, start = c(2021, 3), frequency = 4, series_type = "level"
  )
  result <- concat(x, y)
  expected_result <- ets(
    data = 1:20, start = c(2019, 1), frequency = 4,
    series_type = "level"
  )
  expect_equal(result, expected_result)

  # concat also works for untyped koma_ts inputs already on the level scale
  x <- as_ets(stats::ts(1:10, start = c(2019, 1), frequency = 4))
  y <- as_ets(stats::ts(11:20, start = c(2021, 3), frequency = 4))
  result <- concat(x, y)
  expected_result <- as_ets(stats::ts(1:20, start = c(2019, 1), frequency = 4))
  expect_equal(result, expected_result)

  # arguments in ... must be used
  expect_error(concat(x, y, unused = TRUE))

  # error when not of class koma_ts
  expect_error(concat(as.ts(x), y))
  expect_error(concat(x, as.ts(y)))

  # Case when ts do not align
  x <- ets(
    data = 1:9, start = c(2019, 1), frequency = 4, series_type = "level"
  )
  y <- ets(
    data = 11:20, start = c(2021, 3), frequency = 4, series_type = "level"
  )
  result <- suppressWarnings(concat(x, y))
  expected_result <- ets(
    data = c(1:9, NA, 11:20), start = c(2019, 1),
    frequency = 4, series_type = "level"
  )
  expect_equal(result, expected_result)
  expect_warning(concat(x, y), "Time series did not align")

  # start cannot be after end
  expect_error(concat(y, x))

  # Case x end and y start match but are not equal
  x <- ets(
    data = 1:11, start = c(2019, 1), frequency = 4, series_type = "level"
  )
  y <- ets(
    data = 1:10, start = c(2021, 3), frequency = 4, series_type = "level"
  )
  expect_error(concat(x, y))
  # Case x end and y start match and are equal
  y <- ets(
    data = 11:20, start = c(2021, 3), frequency = 4, series_type = "level"
  )
  result <- concat(x, y)
  expected_result <- ets(
    data = c(1:10, 11:20), start = c(2019, 1),
    frequency = 4, series_type = "level"
  )
  expect_equal(result, expected_result)

  # Case x end is after y start
  x <- ets(
    data = 1:12, start = c(2019, 1), frequency = 4, series_type = "level"
  )
  y <- ets(
    data = 1:10, start = c(2021, 3), frequency = 4, series_type = "level"
  )
  expect_error(concat(x, y))

  ## concat.list
  # Case x and y are lists of ets
  x <- list(
    x = ets(
      data = 1:10, start = c(2019, 1), frequency = 4, series_type = "level"
    ),
    y = ets(
      data = 1:10, start = c(2018, 1), frequency = 4, series_type = "level"
    )
  )
  y <- list(
    x = ets(
      data = 1:10, start = c(2021, 3), frequency = 4, series_type = "level"
    ),
    y = ets(
      data = 1:10, start = c(2020, 3), frequency = 4, series_type = "level"
    )
  )
  result <- concat(x, y)
  expected_result <- list(
    x = ets(c(1:10, 1:10),
      start = c(2019, 1), frequency = 4, series_type = "level"
    ),
    y = ets(c(1:10, 1:10),
      start = c(2018, 1), frequency = 4, series_type = "level"
    )
  )
  expect_equal(result, expected_result)

  # error when type mismatch
  expect_error(concat(list(x = x), list(x = as.ts(y))), "Not all elements in")

  # eror when missing names
  expect_error(
    concat(list(x = y$x, z = y$y, w = y$y), x),
    "elements are missing in `y`"
  )

  ## concat.mts
  # Case x and y are mets
  result <- concat(as_mets(x), as_mets(y))
  expect_equal(result, as_mets(expected_result))

  result <- concat(as_mets(x), y)
  expect_equal(result, as_mets(expected_result))

  # error on type mismatch
  expect_error(concat(as_mets(x), as.ts(y)))
})

test_that("rebase", {
  x <- ets(1:10, start = c(2000, 1), frequency = 4)
  start <- c(2001, 1)
  end <- c(2001, 4)

  result <- rebase(x, start, end)

  base_x <- mean(stats::window(x, start = start, end = end))
  expect_equal(result, x / base_x * 100)

  # Case rebase list
  x <- list(
    var1 = ets(1:10, start = c(2000, 1), frequency = 4),
    var2 = ets(11:20, start = c(2000, 1), frequency = 4)
  )

  start <- c(2001, 1)
  end <- c(2001, 4)
  # Test 1: Using specified date window
  result <- rebase(x, start = start, end = end)

  base_var1 <- mean(stats::window(x$var1, start = start, end = end))
  base_var2 <- mean(stats::window(x$var2, start = start, end = end))

  expect_equal(result$var1, x$var1 / base_var1 * 100)
  expect_equal(result$var2, x$var2 / base_var2 * 100)

  # Test 2: dates is NULL
  suppressWarnings(
    expect_error(rebase(x, NULL))
  )
  suppressWarnings(
    expect_error(rebase(x, start = 1))
  )
  expect_error(rebase(x, start = NA, end = 4))

  # Case rebase mts
  x <- ets(cbind(var1 = c(1:10), var2 = c(11:20)),
    start = c(2000, 1), frequency = 4
  )

  start <- c(2001, 1)
  end <- c(2001, 4)

  result <- rebase(x, start, end)

  base_var1 <- mean(stats::window(x[, "var1"], start = start, end = end))
  base_var2 <- mean(stats::window(x[, "var2"], start = start, end = end))

  expect_equal(result[, "var1"], x[, "var1"] / base_var1 * 100)
  expect_equal(result[, "var2"], x[, "var2"] / base_var2 * 100)

  # arguments in ... must be used
  expect_error(rebase(x, start = start, end = end, unused = TRUE))
})

test_that("rebase validates the index period", {
  x <- ets(1:10, start = c(2000, 1), frequency = 4)

  # integer dates work like numeric ones
  expect_equal(rebase(x, c(2001L, 1L), c(2001L, 4L)), rebase(x, c(2001, 1), c(2001, 4)))

  expect_error(rebase(x, "2001", c(2001, 4)), "must be dates", class = "rlang_error")
  expect_error(rebase(x, c(2001, NA), c(2001, 4)), "must be dates", class = "rlang_error")
  # partly and fully outside the series, and start after end
  expect_error(rebase(x, c(1999, 1), c(2000, 4)), "within the series", class = "rlang_error")
  expect_error(rebase(x, c(2005, 1), c(2005, 4)), "within the series", class = "rlang_error")
  expect_error(rebase(x, c(2001, 4), c(2001, 1)), "within the series", class = "rlang_error")

  y <- x
  y[5] <- NA
  expect_error(rebase(y, c(2001, 1), c(2001, 4)), "finite and non-zero", class = "rlang_error")
  z <- ets(c(0, 0, 0, 0, 1, 2), start = c(2000, 1), frequency = 4)
  expect_error(rebase(z, c(2000, 1), c(2000, 4)), "finite and non-zero", class = "rlang_error")
})

test_that("rebase.list throws error when elements not of type koma_ts", {
  # Case rebase list
  x <- list(
    var1 = stats::ts(1:10, start = c(2000, 1), frequency = 4),
    var2 = ets(11:20, start = c(2000, 1), frequency = 4)
  )

  expect_error(
    rebase(x, start = c(2001, 1), end = c(2001, 4)),
    "Elements of list"
  )
})

test_that("get type", {
  mts_obj <- stats::ts(
    matrix(
      c(100, 102, 104, 99, 98, 1, 4, 5, 9, 10, 98, 97, 95, 101, 102),
      ncol = 3
    ),
    start = c(2020, 4), frequency = 4
  )
  x <- as_ets(
    mts_obj,
    series_type = c("level", "rate", "level"),
    value_type = c("real", "nominal", "nominal"),
    method = "percentage"
  )

  x_2 <- rate(x)
  x_3 <- level(x_2)

  expect_equal(
    names(filter_by_attribute(x, attribute = "value_type", value = "nominal")),
    c("Series 2", "Series 3")
  )
  expect_equal(
    names(filter_by_attribute(
      x,
      attribute = "value_type",
      value = "nominal",
      var = c("Series 2")
    )),
    c("Series 2")
  )

  y <- as_list(x)
  expect_equal(
    names(filter_by_attribute(y, attribute = "value_type", value = "nominal")),
    c("Series 2", "Series 3")
  )
  expect_equal(
    names(filter_by_attribute(
      y,
      attribute = "value_type",
      value = "nominal",
      var = c("Series 2")
    )),
    c("Series 2")
  )
  expect_equal(
    names(filter_by_attribute(
      y,
      attribute = "value_type",
      value = "nominal",
      var = c("Series 2", "Series 3")
    )),
    c("Series 2", "Series 3")
  )
  expect_equal(
    names(filter_by_attribute(y, attribute = "series_type", value = "rate")),
    "Series 2"
  )

  expect_error(
    filter_by_attribute(y, attribute = "series_type", value = c("level", "nominal"))
  )

  z <- filter_by_attribute(y, attribute = "series_type", value = "level")
  expect_equal(
    names(filter_by_attribute(z, attribute = "value_type", value = "nominal")),
    "Series 3"
  )

  # arguments in ... must be used
  expect_error(filter_by_attribute(
    x,
    attribute = "series_type",
    value = "level",
    unused = TRUE
  ))
})

test_that("rate and level throw error on missing type and method", {
  x <- ets(
    c(2, -1, 3, -2),
    frequency = 4, start = c(2019, 1),
    series_type = "level", value_type = "real"
  )
  expect_error(rate(x), "Method cannot be NULL")

  x <- ets(
    c(2, -1, 3, -2),
    frequency = 4, start = c(2019, 1),
    series_type = "rate", value_type = "real"
  )
  expect_error(level(x), "Method cannot be NULL")

  x <- ets(
    c(2, -1, 3, -2),
    frequency = 4, start = c(2019, 1),
    method = "percentage"
  )

  expect_error(rate(x), "Type cannot be NULL")
  expect_error(level(x), "Type cannot be NULL")
})

test_that("anker date has to match timeseries start", {
  y <- ets(
    c(100, 101, 99, 103),
    frequency = 4, start = c(2019, 1),
    series_type = "level", method = "percentage"
  )

  x <- rate(y)
  attr(x, "anker") <- c(100, 2018.75)

  expect_error(level(x), "anker date")
})

test_that("rate, uses correct anker despite NAs", {
  y <- ets(
    c(NA, NA, 100, 101, 99, 103),
    frequency = 4, start = c(2019, 1),
    series_type = "level", method = "percentage"
  )

  x <- rate(y)
  attr(x, "anker") <- c(100, 2019.5)

  expect_equal(level(x), window(y, start = c(2019.5)))
})

test_that("rate and level, with method transform none", {
  x <- ets(
    c(1, 2, 1, 2),
    frequency = 4, start = c(2019, 1),
    series_type = "rate", method = "none"
  )
  y <- rate(x)
  expected_y <- structure(
    c(1, 2, 1, 2),
    tsp = c(2019, 2019.75, 4),
    class = c("koma_ts", "ts"),
    series_type = "rate",
    method = "none",
    ets_attributes = c("series_type", "method", "anker"),
    anker = NA
  )

  expect_equal(y, expected_y)

  attr(x, "anker") <- c(1, 2018.75)
  attr(x, "ets_attributes") <- c(attr(x, "ets_attributes"), "anker")

  y <- rate(x)

  expect_equal(y, x)

  y <- level(x)
  expect_equal(attr(y, "series_type"), "level")
  expect_equal(c(y), c(1, 2, 1, 2))
})
