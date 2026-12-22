test_that("setup function", {
  simulator <- SimulatorReference$new()
  # User-defined transformation as a function
  transformation_function <- population_transformation(
    replicates = 4, time_steps = 10, years_per_step = 1,
    populations = 7, demographic_stochasticity = TRUE,
    density_stages = c(0, 1, 1),
    transformation = function(params) 0.33,
    simulator
  )
  expect_type(transformation_function, "closure")
  expect_named(formals(transformation_function), c("r", "tm", "carrying_capacity", "stage_abundance", "occupied_indices"))
  expect_named(
    environment(transformation_function)[["params"]],
    c(
      "replicates", "time_steps", "years_per_step", "populations", "stages", "demographic_stochasticity",
      "density_stages", "simulator"
    )
  )
  expect_equal(
    environment(transformation_function)[["params"]][c(
      "replicates", "time_steps", "years_per_step",
      "populations", "stages", "demographic_stochasticity",
      "density_stages"
    )],
    list(
      replicates = 4, time_steps = 10, years_per_step = 1, populations = 7, stages = 3,
      demographic_stochasticity = TRUE, density_stages = c(0, 1, 1)
    )
  )
  # User-defined transformation as list with function
  transformation_function <- population_transformation(
    replicates = 4, time_steps = 10, years_per_step = 1,
    populations = 7, demographic_stochasticity = TRUE,
    density_stages = c(0, 1, 1),
    transformation = list(a = 1, function(params) 0.33, b = 2),
    simulator
  )
  expect_type(transformation_function, "closure")
  expect_named(
    environment(transformation_function)[["params"]],
    c(
      "replicates", "time_steps", "years_per_step", "populations", "stages", "demographic_stochasticity",
      "density_stages", "simulator", "a", "b"
    )
  )
  expect_equal(environment(transformation_function)[["params"]][c("a", "b")], list(a = 1, b = 2))
})

test_that("user-defined transformation", {
  simulator <- SimulatorReference$new()
  test_function_1 <- function(params) { # add one to occupied density stages
    params$simulator$attached$params <- params # attach to reference object
    extra_stage_abundance <- params$stage_abundance
    extra_stage_abundance[which(params$density_stages > 0), params$occupied_indices] <-
      extra_stage_abundance[which(params$density_stages > 0), params$occupied_indices] + 1
    return(extra_stage_abundance)
  }
  transformation_function <- population_transformation(
    replicates = 4, time_steps = 10, years_per_step = 1,
    populations = 7, demographic_stochasticity = TRUE,
    density_stages = c(0, 1, 1),
    transformation = list(a = 1, test_function_1, b = 2),
    simulator
  )
  carrying_capacity <- rep(10, 7)
  stage_abundance <- matrix(c(
    7, 13, 0, 26, 0, 39, 47,
    2, 0, 6, 8, 0, 12, 13,
    0, 3, 4, 6, 0, 9, 10
  ), nrow = 3, ncol = 7, byrow = TRUE)
  occupied_indices <- (1:7)[-5]
  expected_stage_abundance <- stage_abundance
  expected_stage_abundance[2:3, (1:7)[-5]] <- expected_stage_abundance[2:3, (1:7)[-5]] + 1
  expect_equal(
    transformation_function(r = 2, tm = 6, carrying_capacity, stage_abundance, occupied_indices),
    list(stage_abundance = expected_stage_abundance)
  )
  expect_named(simulator$attached$params, c(
    "replicates", "time_steps", "years_per_step", "populations", "stages",
    "demographic_stochasticity", "density_stages", "simulator", "a", "b", "r",
    "tm", "carrying_capacity", "stage_abundance", "occupied_indices"
  ))
  expect_equal(
    simulator$attached$params[c("a", "b", "r", "tm", "carrying_capacity", "stage_abundance", "occupied_indices")],
    list(
      a = 1, b = 2, r = 2, tm = 6, carrying_capacity = carrying_capacity,
      stage_abundance = stage_abundance, occupied_indices = occupied_indices
    )
  )
  # Transforming carrying capacity as well
  test_function_2 <- function(params) { # add one to occupied density stages
    extra_stage_abundance <- params$stage_abundance
    extra_stage_abundance[which(params$density_stages > 0), params$occupied_indices] <-
      extra_stage_abundance[which(params$density_stages > 0), params$occupied_indices] + 1
    return(list(stage_abundance = extra_stage_abundance, carrying_capacity = params$carrying_capacity + 10))
  }
  transformation_function <- population_transformation(
    replicates = 4, time_steps = 10, years_per_step = 1,
    populations = 7, demographic_stochasticity = TRUE,
    density_stages = c(0, 1, 1),
    transformation = list(a = 1, test_function_2, b = 2),
    simulator
  )
  expect_equal(
    transformation_function(r = 2, tm = 6, carrying_capacity, stage_abundance, occupied_indices),
    list(stage_abundance = expected_stage_abundance, carrying_capacity = carrying_capacity + 10)
  )

  # Errors name the function, time step and replicate
  make_transformation <- function(test_function, name = "test_transf") {
    population_transformation(
      replicates = 4, time_steps = 10, years_per_step = 1,
      populations = 7, demographic_stochasticity = TRUE,
      density_stages = c(0, 1, 1),
      transformation = list(a = 1, test_function, b = 2),
      simulator, name = name
    )
  }
  run_transformation <- function(transformation_function) {
    transformation_function(r = 2, tm = 6, carrying_capacity, stage_abundance, occupied_indices)
  }
  expect_error(
    run_transformation(make_transformation(function(params) stop("test error"), name = "harvest")),
    "^Error produced within user-defined harvest function at time step 6 \\(replicate 2\\): test error$"
  )
  expect_error(
    run_transformation(make_transformation(function(params) list(stage_abundance = params$stage_abundance))),
    "^When returning a list, the user-defined test_transf function at time step 6 \\(replicate 2\\) should contain stage_abundance and carrying_capacity$"
  )
  expect_error(
    run_transformation(make_transformation(function(params) NULL)),
    "^User-defined test_transf function at time step 6 \\(replicate 2\\) returned NULL instead of stage abundances"
  )
  expect_error(
    run_transformation(make_transformation(function(params) t(params$stage_abundance))),
    "^Stage abundances returned by user-defined test_transf function at time step 6 \\(replicate 2\\) have dimensions 7 x 3, expected 3 x 7$"
  )
  expect_error(
    run_transformation(make_transformation(function(params) {
      params$stage_abundance[1] <- NA
      params$stage_abundance
    })),
    "^Non-finite stage abundances returned by user-defined test_transf function at time step 6 \\(replicate 2\\): 1 value is NA, NaN or Inf$"
  )
  expect_error(
    run_transformation(make_transformation(function(params) params$stage_abundance - 1)),
    "^Negative stage abundances returned by user-defined test_transf function at time step 6 \\(replicate 2\\): 6 values are below zero$"
  )
  expect_error(
    run_transformation(make_transformation(function(params) {
      list(stage_abundance = params$stage_abundance, carrying_capacity = c(NA, -10, params$carrying_capacity[-(1:2)]))
    })),
    "^Non-finite carrying capacities returned by user-defined test_transf function at time step 6 \\(replicate 2\\): 1 value is NA, NaN or Inf$"
  )
  expect_error(
    run_transformation(make_transformation(function(params) {
      list(stage_abundance = params$stage_abundance, carrying_capacity = params$carrying_capacity - 20)
    })),
    "^Negative carrying capacities returned by user-defined test_transf function at time step 6 \\(replicate 2\\): 7 values are below zero$"
  )
  expect_error(
    run_transformation(make_transformation(function(params) {
      list(stage_abundance = params$stage_abundance, carrying_capacity = params$carrying_capacity[1:6])
    })),
    "^Carrying capacities returned by user-defined test_transf function at time step 6 \\(replicate 2\\) have length 6, expected 7$"
  )
})

test_that("user-defined transformation in a single-stage model can return a vector", {
  transformation_function <- population_transformation(
    replicates = 1, time_steps = 10, years_per_step = 1,
    populations = 7, demographic_stochasticity = TRUE,
    density_stages = 1,
    transformation = function(params) as.vector(params$stage_abundance) + 1,
    SimulatorReference$new()
  )
  stage_abundance <- matrix(c(7, 13, 0, 26, 0, 39, 47), nrow = 1)
  expect_equal(
    transformation_function(r = 1, tm = 1, rep(50, 7), stage_abundance, (1:7)[-5]),
    list(stage_abundance = stage_abundance + 1)
  )
})
