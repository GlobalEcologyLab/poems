test_that("user_function_location formats the time step and replicate", {
  expect_equal(user_function_location(r = 2, tm = 37), " at time step 37 (replicate 2)")
  expect_equal(user_function_location(), "")
  expect_equal(user_function_location(r = 2), "")
  expect_equal(user_function_location(tm = 37), "")
})

test_that("run_user_function returns the function's result", {
  expect_equal(
    run_user_function(function(params) params$x * 2, list(x = 3), "harvest", r = 1, tm = 2),
    6
  )
})

test_that("run_user_function reports where a user function failed", {
  expect_error(
    run_user_function(function(params) stop("boom"), list(), "harvest", r = 1, tm = 3),
    "^Error produced within user-defined harvest function at time step 3 \\(replicate 1\\): boom$"
  )
  # without a location, and without repeating "Error in ..."
  expect_error(
    run_user_function(function(params) stop("boom"), list(), "dispersal"),
    "^Error produced within user-defined dispersal function: boom$"
  )
})

test_that("run_user_function lets the user function's own warnings through", {
  expect_warning(
    result <- run_user_function(function(params) {
      warning("careful")
      1
    }, list(), "harvest"),
    "careful"
  )
  expect_equal(result, 1)
})

test_that("check_user_result accepts a result of the expected shape", {
  x <- matrix(c(1, 2, 3, 0, 5, 6), 2, 3)
  expect_equal(check_user_result(x, c(2, 3), "stage abundances", "harvest"), x)
  expect_equal(check_user_result(c(10, 0, 5), 3, "carrying capacities", "harvest"), c(10, 0, 5))
})

test_that("check_user_result reshapes a plain vector of the right length", {
  # single-stage models: a vector of length populations becomes 1 x populations
  expect_equal(
    check_user_result(c(4, 5, 6), c(1, 3), "stage abundances", "harvest"),
    matrix(c(4, 5, 6), 1, 3)
  )
})

test_that("check_user_result reports NULL and non-numeric results", {
  expect_error(
    check_user_result(NULL, c(2, 3), "stage abundances", "harvest", r = 1, tm = 4),
    "^User-defined harvest function at time step 4 \\(replicate 1\\) returned NULL instead of stage abundances"
  )
  expect_error(
    check_user_result(matrix("a", 2, 3), c(2, 3), "stage abundances", "harvest", r = 1, tm = 4),
    "^Stage abundances returned by user-defined harvest function at time step 4 \\(replicate 1\\) are not numeric \\(class: matrix, array\\)$"
  )
})

test_that("check_user_result reports results of the wrong size or shape", {
  expect_error(
    check_user_result(1:5, c(2, 3), "stage abundances", "harvest", r = 1, tm = 4),
    "^Stage abundances returned by user-defined harvest function at time step 4 \\(replicate 1\\) have length 5, expected 6 \\(2 x 3\\)$"
  )
  expect_error(
    check_user_result(matrix(1, 3, 2), c(2, 3), "stage abundances", "harvest", r = 1, tm = 4),
    "^Stage abundances returned by user-defined harvest function at time step 4 \\(replicate 1\\) have dimensions 3 x 2, expected 2 x 3$"
  )
  expect_error(
    check_user_result(1:2, 3, "carrying capacities", "harvest"),
    "^Carrying capacities returned by user-defined harvest function have length 2, expected 3$"
  )
})

test_that("check_user_result reports non-finite values", {
  expect_error(
    check_user_result(c(1, NA, Inf), c(1, 3), "stage abundances", "harvest", r = 1, tm = 4),
    "^Non-finite stage abundances returned by user-defined harvest function at time step 4 \\(replicate 1\\): 2 values are NA, NaN or Inf$"
  )
  expect_error(
    check_user_result(c(1, NaN, 3), c(1, 3), "stage abundances", "harvest"),
    "^Non-finite stage abundances returned by user-defined harvest function: 1 value is NA, NaN or Inf$"
  )
})

test_that("check_user_result reports negative values", {
  expect_error(
    check_user_result(c(1, -1, 3), c(1, 3), "stage abundances", "harvest", r = 1, tm = 4),
    "^Negative stage abundances returned by user-defined harvest function at time step 4 \\(replicate 1\\): 1 value is below zero$"
  )
  expect_error(
    check_user_result(c(-1, -2, 3), 3, "carrying capacities", "harvest"),
    "^Negative carrying capacities returned by user-defined harvest function: 2 values are below zero$"
  )
})

test_that("check_conservation accepts individuals moved between populations", {
  before <- matrix(c(10, 0, 5, 2, 0, 8), 2, 3) # 2 stages x 3 populations
  after <- matrix(c(5, 1, 10, 1, 0, 8), 2, 3) # same stage totals (15, 10)
  expect_invisible(check_conservation(before, after, "dispersal", r = 1, tm = 3))
  expect_silent(check_conservation(before, after, "dispersal"))
})

test_that("check_conservation reports stages whose totals changed", {
  before <- matrix(c(10, 0, 5, 2, 0, 8), 2, 3) # stage totals 15, 10
  after <- matrix(c(10, 0, 5, 1, 0, 7), 2, 3) # stage totals 15, 8
  expect_error(
    check_conservation(before, after, "dispersal", r = 1, tm = 3),
    paste0(
      "^Number of individuals changed by user-defined dispersal function at time step 3 \\(replicate 1\\): ",
      "stage 2 went from 10 to 8\\. Dispersal should move individuals between populations, not add or remove them\\.$"
    )
  )
  after <- matrix(c(11, 0, 5, 1, 0, 7), 2, 3) # stage totals 16, 8
  expect_error(
    check_conservation(before, after, "dispersal"),
    "stage 1 went from 15 to 16, stage 2 went from 10 to 8\\."
  )
})

test_that("check_user_result can check values in a subset only", {
  x <- array(c(1, 2, NaN, -1), c(1, 1, 4))
  # only the first two populations are checked for values
  expect_equal(
    check_user_result(x, c(1, 1, 4), "transition rates", "density dependence", value_index = 1:2),
    x
  )
  expect_error(
    check_user_result(x, c(1, 1, 4), "transition rates", "density dependence", value_index = 1:3),
    "^Non-finite transition rates returned by user-defined density dependence function: 1 value is NA, NaN or Inf$"
  )
  # the shape is still checked in full
  expect_error(
    check_user_result(x[1:3], c(1, 1, 4), "transition rates", "density dependence", value_index = 1:2),
    "have length 3, expected 4"
  )
})
