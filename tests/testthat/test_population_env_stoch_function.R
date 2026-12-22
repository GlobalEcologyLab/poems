test_that("setup function", {
  fecundity_matrix <- array(c(0, 0, 0, 3, 0, 0, 4, 0, 0), c(3, 3))
  survival_matrix <- array(c(0, 0.5, 0, 0, 0, 0.7, 0, 0, 0.8), c(3, 3))
  standard_deviation <- (fecundity_matrix + survival_matrix) * 0.3
  # No correlation
  env_stoch_function <- population_env_stoch(
    populations = 7, fecundity_matrix, fecundity_max = NULL, survival_matrix,
    standard_deviation, correlation = NULL
  )
  expect_type(env_stoch_function, "closure")
  expect_named(formals(env_stoch_function), c("fecundity_array", "survival_array", "occupied_indices"))
  expect_false(environment(env_stoch_function)[["use_env_correlation"]])
  # With correlation
  spatial_correlation <- SpatialCorrelation$new(
    coordinates = array(c(1:4, 4:1), c(7, 2)), correlation_amplitude = 0.6,
    correlation_breadth = 15000, compact_only = FALSE
  )
  spatial_correlation$calculate_correlations(decimals = 6)
  spatial_correlation$calculate_compact_decomposition(threshold = NULL)
  # Environmental correlation matrix
  env_stoch_function <- population_env_stoch(
    populations = 7, fecundity_matrix, fecundity_max = NULL,
    survival_matrix, standard_deviation,
    correlation = list(correlation_matrix = spatial_correlation$correlation_matrix)
  )
  expect_true(environment(env_stoch_function)[["use_env_correlation"]])
  expect_equal(
    environment(env_stoch_function)[["t_decomposition_compact_matrix"]],
    spatial_correlation$t_decomposition_compact_matrix
  )
  expect_equal(
    environment(env_stoch_function)[["t_decomposition_compact_map"]],
    spatial_correlation$t_decomposition_compact_map
  )
  # Pre-calculated transposed (Cholesky) decomposition matrix
  env_stoch_function <- population_env_stoch(
    populations = 7, fecundity_matrix, fecundity_max = NULL,
    survival_matrix, standard_deviation,
    correlation = list(t_decomposition_matrix = spatial_correlation$t_decomposition_matrix)
  )
  expect_true(environment(env_stoch_function)[["use_env_correlation"]])
  expect_equal(
    environment(env_stoch_function)[["t_decomposition_compact_matrix"]],
    spatial_correlation$t_decomposition_compact_matrix
  )
  expect_equal(
    environment(env_stoch_function)[["t_decomposition_compact_map"]],
    spatial_correlation$t_decomposition_compact_map
  )
  # Compact transposed (Cholesky) decomposition matrix and a corresponding map of population indices
  env_stoch_function <- population_env_stoch(
    populations = 7, fecundity_matrix, fecundity_max = NULL,
    survival_matrix, standard_deviation,
    correlation = list(
      t_decomposition_compact_matrix = spatial_correlation$t_decomposition_compact_matrix,
      t_decomposition_compact_map = spatial_correlation$t_decomposition_compact_map
    )
  )
  expect_true(environment(env_stoch_function)[["use_env_correlation"]])
  expect_equal(
    environment(env_stoch_function)[["t_decomposition_compact_matrix"]],
    spatial_correlation$t_decomposition_compact_matrix
  )
  expect_equal(
    environment(env_stoch_function)[["t_decomposition_compact_map"]],
    spatial_correlation$t_decomposition_compact_map
  )
})

test_that("setup converts standard deviations to link-scale spreads once", {
  fecundity_matrix <- array(c(0, 0, 0, 3, 0, 0, 4, 0, 0), c(3, 3))
  survival_matrix <- array(c(0, 0.5, 0, 0, 0, 0.7, 0, 0, 0.8), c(3, 3))
  standard_deviation <- (fecundity_matrix + survival_matrix) * 0.3
  env_stoch_function <- population_env_stoch(
    populations = 7, fecundity_matrix, fecundity_max = NULL, survival_matrix,
    standard_deviation, correlation = NULL
  )
  env <- environment(env_stoch_function)
  fecundity_index <- which(fecundity_matrix > 0)
  expect_equal(
    env[["fecundity_sigma"]][fecundity_index],
    sqrt(log(1 + (standard_deviation[fecundity_index] / fecundity_matrix[fecundity_index])^2))
  )
  survival_index <- which(survival_matrix > 0)
  expect_equal(
    env[["survival_sigma"]][survival_index],
    standard_deviation[survival_index] / (survival_matrix[survival_index] * (1 - survival_matrix[survival_index]))
  )
  # a single standard deviation applies to every rate
  env_stoch_function <- population_env_stoch(
    populations = 7, fecundity_matrix = matrix(2), fecundity_max = NULL,
    survival_matrix = matrix(0), standard_deviation = 0.5, correlation = NULL
  )
  expect_equal(environment(env_stoch_function)[["fecundity_sigma"]][1], sqrt(log(1 + 0.25^2)))
})

test_that("setup stops when a survival rate cannot have the requested standard deviation", {
  fecundity_matrix <- array(c(0, 0, 0, 3, 0, 0, 4, 0, 0), c(3, 3))
  survival_matrix <- array(c(0, 0.5, 0, 0, 0, 0.7, 0, 0, 0.8), c(3, 3))
  standard_deviation <- (fecundity_matrix + survival_matrix) * 0.3
  standard_deviation[3, 3] <- 0.4 # survival 0.8 allows less than sqrt(0.8 * 0.2) = 0.4
  expect_error(
    population_env_stoch(
      populations = 7, fecundity_matrix, fecundity_max = NULL, survival_matrix,
      standard_deviation, correlation = NULL
    ),
    paste0(
      "^The standard deviation 0\\.4 for the survival rate 0\\.8 \\(stage matrix row 3, column 3\\) is too large: ",
      "a survival rate of 0\\.8 can have a standard deviation below 0\\.4 only$"
    )
  )
})

test_that("fecundities keep their mean and survivals their median", {
  populations <- 40000
  fecundity_matrix <- array(c(0, 0, 3, 0), c(2, 2))
  survival_matrix <- array(c(0, 0.5, 0, 0.8), c(2, 2))
  standard_deviation <- array(c(0, 0.05, 0.9, 0.04), c(2, 2))
  env_stoch_function <- population_env_stoch(
    populations, fecundity_matrix, fecundity_max = NULL, survival_matrix,
    standard_deviation, correlation = NULL
  )
  fecundity_array <- array(fecundity_matrix, c(2, 2, populations))
  survival_array <- array(survival_matrix, c(2, 2, populations))
  set.seed(42)
  result <- env_stoch_function(fecundity_array, survival_array, 1:populations)
  # fecundity: mean and standard deviation as given
  fecundities <- result$fecundity_array[1, 2, ]
  expect_equal(mean(fecundities), 3, tolerance = 4 * 0.9 / sqrt(populations) / 3)
  expect_equal(stats::sd(fecundities), 0.9, tolerance = 0.03)
  # survival: median as given, and (for small standard deviations) the standard deviation close to it
  for (element in list(c(2, 1, 0.5, 0.05), c(2, 2, 0.8, 0.04))) {
    survivals <- result$survival_array[element[1], element[2], ]
    expect_equal(stats::median(survivals), element[3], tolerance = 0.005)
    expect_equal(stats::sd(survivals), element[4], tolerance = 0.05)
  }
  # rates changed by density dependence keep their mean (fecundity) or median (survival)
  survival_array[2, 2, ] <- 0.01
  fecundity_array[1, 2, ] <- 0.05
  set.seed(43)
  result <- env_stoch_function(fecundity_array, survival_array, 1:populations)
  expect_equal(stats::median(result$survival_array[2, 2, ]), 0.01, tolerance = 0.02)
  expect_equal(mean(result$fecundity_array[1, 2, ]), 0.05, tolerance = 0.02)
})

test_that("environmental stochasticity stays finite for vanishingly small rates", {
  fecundity_matrix <- array(c(0, 0, 2, 0), c(2, 2))
  survival_matrix <- array(c(0, 0.5, 0, 0.8), c(2, 2))
  standard_deviation <- (fecundity_matrix + survival_matrix) * 0.2
  env_stoch_function <- population_env_stoch(
    populations = 50, fecundity_matrix, fecundity_max = NULL, survival_matrix,
    standard_deviation, correlation = NULL
  )
  fecundity_array <- array(fecundity_matrix, c(2, 2, 50))
  survival_array <- array(survival_matrix, c(2, 2, 50))
  fecundity_array[1, 2, ] <- 2e-200
  survival_array[2, 1, ] <- 5e-13
  set.seed(1)
  result <- env_stoch_function(fecundity_array, survival_array, 1:50)
  expect_true(all(is.finite(result$fecundity_array)))
  expect_true(all(result$fecundity_array >= 0))
  expect_true(all(is.finite(result$survival_array)))
  expect_true(all(result$survival_array >= 0 & result$survival_array <= 1))
})

test_that("environmental stochasticity leaves zero and one survival rates unchanged", {
  fecundity_matrix <- array(c(0, 0, 2, 0), c(2, 2))
  survival_matrix <- array(c(0, 0.5, 0, 0.8), c(2, 2))
  standard_deviation <- (fecundity_matrix + survival_matrix) * 0.2
  env_stoch_function <- population_env_stoch(
    populations = 3, fecundity_matrix, fecundity_max = NULL, survival_matrix,
    standard_deviation, correlation = NULL
  )
  fecundity_array <- array(fecundity_matrix, c(2, 2, 3))
  survival_array <- array(survival_matrix, c(2, 2, 3))
  survival_array[2, 1, ] <- c(0, 1, 0.5)
  set.seed(2)
  result <- env_stoch_function(fecundity_array, survival_array, 1:3)
  expect_equal(result$survival_array[2, 1, 1:2], c(0, 1))
})

test_that("environmental stochasticity applies correlated deviates on the link scales", {
  fecundity_matrix <- array(c(0, 0, 0, 3, 0, 0, 4, 0, 0), c(3, 3))
  survival_matrix <- array(c(0, 0.5, 0, 0, 0, 0.7, 0, 0, 0.8), c(3, 3))
  standard_deviation <- (fecundity_matrix + survival_matrix) * 0.3
  variation_array <- array(rep(seq(0.85, 1.15, 0.05), each = 9), c(3, 3, 7))
  fecundity_array <- array(fecundity_matrix, c(3, 3, 7)) * variation_array
  survival_array <- array(survival_matrix, c(3, 3, 7)) * variation_array
  occupied_indices <- (1:7)[-5]
  spatial_correlation <- SpatialCorrelation$new(
    coordinates = array(c(1:4, 4:1), c(7, 2)), correlation_amplitude = 0.6,
    correlation_breadth = 15000, compact_only = FALSE
  )
  spatial_correlation$calculate_correlations(decimals = 6)
  set.seed(123)
  deviates <- (t(chol(spatial_correlation$correlation_matrix)) %*% stats::rnorm(7))[occupied_indices]
  fecundity_sigma <- sqrt(log(1 + 0.3^2))
  survival_sigma <- standard_deviation / (survival_matrix * (1 - survival_matrix))
  expected_fecundity_array <- fecundity_array
  expected_survival_array <- survival_array
  for (k in seq_along(occupied_indices)) {
    p <- occupied_indices[k]
    f <- fecundity_array[, , p][fecundity_matrix > 0]
    expected_fecundity_array[, , p][fecundity_matrix > 0] <-
      f * exp(fecundity_sigma * deviates[k] - fecundity_sigma^2 / 2)
    s <- survival_array[, , p][survival_matrix > 0]
    expected_survival_array[, , p][survival_matrix > 0] <-
      stats::plogis(stats::qlogis(s) + survival_sigma[survival_matrix > 0] * deviates[k])
  }
  env_stoch_function <- population_env_stoch(
    populations = 7, fecundity_matrix, fecundity_max = NULL,
    survival_matrix, standard_deviation,
    correlation = list(correlation_matrix = spatial_correlation$correlation_matrix)
  )
  set.seed(123)
  expect_equal(
    env_stoch_function(fecundity_array, survival_array, occupied_indices),
    list(fecundity_array = expected_fecundity_array, survival_array = expected_survival_array)
  )
})

test_that("environmental stochasticity rescales stages whose survivals exceed one", {
  fecundity_matrix <- array(c(0, 0, 0, 3, 0, 0, 4, 0, 0), c(3, 3))
  survival_matrix <- array(c(0, 0.5, 0.5, 0, 0.3, 0.7, 0, 0.2, 0.8), c(3, 3))
  standard_deviation <- (fecundity_matrix + survival_matrix) * 0.3
  env_stoch_function <- population_env_stoch(
    populations = 200, fecundity_matrix, fecundity_max = NULL,
    survival_matrix, standard_deviation, correlation = NULL
  )
  set.seed(5)
  result <- env_stoch_function(
    array(fecundity_matrix, c(3, 3, 200)), array(survival_matrix, c(3, 3, 200)), 1:200
  )
  column_totals <- apply(result$survival_array, c(2, 3), sum)
  expect_true(all(column_totals <= 1 + 1e-12))
})
