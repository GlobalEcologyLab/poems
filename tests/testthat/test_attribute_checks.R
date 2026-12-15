context("Unused attribute checks")

make_test_model <- function(...) {
  region <- Region$new(coordinates = array(c(1:4, 4:1), c(7, 2)))
  PopulationModel$new(
    region = region,
    time_steps = 5,
    populations = 7,
    stage_matrix = matrix(c(0, 2.5, 0.8, 0.5), nrow = 2, byrow = TRUE),
    initial_abundance = rep(10, 7),
    carrying_capacity = rep(70, 7),
    ...
  )
}

with_poems_option <- function(level, code) {
  old <- options(poems.unused_attributes = level)
  on.exit(options(old))
  code
}

harvest_function <- function(params) {
  round(params$stage_abundance * (1 - params$rate))
}

test_that("a correctly specified model runs silently", {
  model <- make_test_model(harvest = list(harvest_function, rate = 0.1))
  expect_silent(population_simulator(model))
  expect_equal(model$implicitly_attached(), character(0))
})

test_that("implicitly attached values are recorded, direct assignments are not", {
  model <- make_test_model(harvest_rate = 0.1)
  expect_equal(model$implicitly_attached(), "harvest_rate")
  model$attached$my_notes <- "explicit"
  expect_equal(model$implicitly_attached(), "harvest_rate")
})

test_that("unread attached values are reported with a suggestion", {
  model <- make_test_model(
    harvest = list(harvest_function, rate = 0.1),
    rate = 0.2
  )
  expect_message(
    population_simulator(model),
    "`rate` was set on the model.*Did you mean `harvest\\$rate`"
  )
  model <- make_test_model(carying_capacity = rep(70, 7))
  expect_message(
    population_simulator(model),
    "`carying_capacity`.*Did you mean `carrying_capacity`"
  )
})

test_that("explicitly attached values are not reported", {
  model <- make_test_model()
  model$attached$my_notes <- "metadata"
  expect_silent(population_simulator(model))
})

test_that("attached user-defined processes in simulation_order are not reported", {
  model <- make_test_model(
    culling = list(harvest_function, rate = 0.1),
    simulation_order = c("transition", "culling", "results")
  )
  expect_true("culling" %in% model$implicitly_attached())
  expect_silent(population_simulator(model))
})

test_that("custom aliases into real attributes or user processes are accepted", {
  model <- make_test_model(
    attribute_aliases = list(
      h_rate = "harvest$rate",
      c_rate = "culling$rate"
    ),
    harvest = list(harvest_function, rate = 0.1),
    culling = list(harvest_function, rate = 0.1),
    simulation_order = c("transition", "harvest", "culling", "results")
  )
  model$set_attributes(h_rate = 0.2, c_rate = 0.3)
  expect_equal(model$harvest$rate, 0.2)
  expect_silent(population_simulator(model))
})

test_that("aliases pointing nowhere the simulator reads are reported", {
  model <- make_test_model(
    attribute_aliases = list(h_rate = "harvst$rate"),
    harvest = list(harvest_function, rate = 0.1)
  )
  model$set_attributes(h_rate = 0.2)
  w <- capture_messages(population_simulator(model))
  expect_length(w, 1)
  expect_match(w, "Alias `h_rate` points to `harvst\\$rate`.*Did you mean `harvest`")
  # the attached root is reported once, via the alias, not again as an attached value
  expect_false(grepl("`harvst` was set on the model", w))
})

test_that("aliases that hide an attribute of the same name are reported", {
  model <- make_test_model(
    harvest = list(harvest_function, rate = 0.1),
    attribute_aliases = list(replicates = "harvest$rate")
  )
  expect_message(
    population_simulator(model),
    "Alias `replicates` has the same name as the PopulationModel attribute"
  )
})

test_that("NA placeholders in user function lists are reported", {
  model <- make_test_model(
    harvest = list(harvest_function, rate = 0.1, harvest_max_n = NA)
  )
  expect_message(
    population_simulator(model),
    "`harvest\\$harvest_max_n` is still NA when the simulation starts"
  )
})

test_that("process lists without a function are always an error", {
  model <- make_test_model(harvest = list(rate = 0.1))
  expect_error(
    population_simulator(model),
    "`harvest` is a list but contains no function"
  )
  with_poems_option(
    ("message"),
    expect_error(population_simulator(model), "contains no function")
  )
})

test_that("the poems.unused_attributes option controls reporting", {
  model <- make_test_model(rate = 0.2)
  expect_message(population_simulator(model), "`rate` was set on the model")
  with_poems_option(
    ("warning"),
    expect_warning(population_simulator(model), "`rate` was set on the model")
  )
  expect_silent(suppressMessages(population_simulator(model)))
  with_poems_option(
    ("error"),
    expect_error(population_simulator(model), "`rate` was set on the model")
  )
  with_poems_option(
    ("loud"),
    expect_error(population_simulator(model), "must be one of")
  )
})

test_that("list inputs to population_simulator are not checked", {
  model <- make_test_model(rate = 0.2)
  expect_silent(population_simulator(model$get_attributes()))
})

test_that("unread sample columns are reported before a simulation manager run", {
  TEST_DIRECTORY <- tempdir()
  model <- make_test_model(harvest = list(harvest_function, rate = 0.1))
  sim_manager <- SimulationManager$new(
    model_template = model,
    sample_data = data.frame(time_steps = c(4, 5), rate = c(0.1, 0.2)),
    results_dir = TEST_DIRECTORY
  )
  # by default a message, and the run proceeds (rate is ignored)
  expect_message(
    sim_manager$run(),
    "Sample column `rate` is not read.*Did you mean `harvest\\$rate`.*attribute_aliases = list\\(rate = \"harvest\\$rate\"\\)"
  )
  # as an error, the run stops before any simulations
  with_poems_option(
    ("error"),
    expect_error(sim_manager$run(), "Sample column `rate` is not read")
  )
  # with the suggested alias, the column is read and nothing is reported
  model <- make_test_model(
    harvest = list(harvest_function, rate = 0.1),
    attribute_aliases = list(rate = "harvest$rate")
  )
  sim_manager$model_template <- model
  expect_silent(sim_manager$run())
})

test_that("sample columns used only in results file names are not reported", {
  TEST_DIRECTORY <- file.path(tempdir(), "filename_attributes")
  dir.create(TEST_DIRECTORY, showWarnings = FALSE)
  model <- make_test_model()
  sim_manager <- SimulationManager$new(
    model_template = model,
    sample_data = data.frame(sample_id = c("a", "b"), time_steps = c(4, 5)),
    results_filename_attributes = c("run", "sample_id", "results"),
    results_dir = TEST_DIRECTORY
  )
  expect_silent(sim_manager$run())
  expect_true(all(file.exists(file.path(
    TEST_DIRECTORY,
    c("run_sample_id_a_results.RData", "run_sample_id_b_results.RData")
  ))))
  # a column that is neither read nor in the file names is still reported
  sim_manager$sample_data <- data.frame(
    sample_id = c("a", "b"),
    notes = c("x", "y")
  )
  w <- capture_messages(sim_manager$run())
  expect_true(any(grepl("Sample column `notes` is not read", w)))
  expect_false(any(grepl("`sample_id`", w)))
})

test_that("sample columns behind a broken alias are explained", {
  TEST_DIRECTORY <- tempdir()
  model <- make_test_model(
    harvest = list(harvest_function, rate = 0.1),
    attribute_aliases = list(rate = "harvst$rate")
  )
  sim_manager <- SimulationManager$new(
    model_template = model,
    sample_data = data.frame(rate = c(0.1, 0.2)),
    results_dir = TEST_DIRECTORY
  )
  w <- capture_messages(sim_manager$run())
  expect_true(any(grepl(
    "Sample column `rate`.*The alias `rate` points to `harvst\\$rate`",
    w
  )))
})

test_that("generators with only some inputs sampled are reported", {
  TEST_DIRECTORY <- file.path(tempdir(), "partial_generator")
  unlink(TEST_DIRECTORY, recursive = TRUE)
  dir.create(TEST_DIRECTORY)
  model <- make_test_model()
  generator <- Generator$new(
    description = "carrying capacity",
    generative_requirements = list(carrying_capacity = "function"),
    inputs = c("k_mean", "k_sd"),
    outputs = c("carrying_capacity")
  )
  generator$add_function_template(
    "carrying_capacity",
    function_def = function(params) rep(params$k_mean, 7),
    call_params = c("k_mean", "k_sd")
  )
  sim_manager <- SimulationManager$new(
    model_template = model,
    generators = list(generator),
    sample_data = data.frame(k_mean = c(60, 70), k_sdev = c(1, 2)),
    results_dir = TEST_DIRECTORY
  )
  w <- paste(capture_messages(sim_manager$run()), collapse = "\n")
  expect_match(w, "Generator \"carrying capacity\" will not run.*Missing input\\(s\\): k_sd.*Did you mean `k_sdev`")
  expect_match(w, "Sample column `k_sdev` is not read")
  # the skipped generator does not stop the run
  expect_true(all(file.exists(file.path(
    TEST_DIRECTORY,
    c("sample_1_results.RData", "sample_2_results.RData")
  ))))
  # with all inputs sampled, the generator runs and nothing is reported
  sim_manager$sample_data <- data.frame(k_mean = c(60, 70), k_sd = c(1, 2))
  expect_silent(sim_manager$run())
})

test_that("first sample model is checked once before a manager run", {
  TEST_DIRECTORY <- tempdir()
  model <- make_test_model(
    harvest = list(harvest_function, rate = 0.1, harvest_max_n = NA)
  )
  sim_manager <- SimulationManager$new(
    model_template = model,
    sample_data = data.frame(time_steps = c(4, 5)),
    results_dir = TEST_DIRECTORY
  )
  w <- capture_messages(sim_manager$run())
  expect_length(w, 1)
  expect_match(w, "`harvest\\$harvest_max_n` is still NA")
})
