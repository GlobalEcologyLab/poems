# Internal helpers for running user-defined process functions (translocation,
# harvest, mortality, dispersal, density dependence and other processes named
# in simulation_order) and checking what they return. Errors name the function
# and, when known, the time step and replicate in which the problem occurred.

# Location text for messages, e.g. " at time step 37 (replicate 2)".
# Empty when either the replicate or the time step is unknown.
user_function_location <- function(r = NULL, tm = NULL) {
  if (is.null(r) || is.null(tm)) {
    return("")
  }
  sprintf(" at time step %s (replicate %s)", tm, r)
}

# Run a user-defined function on its params list. An error inside it is
# rethrown with the function's name and location, and the user's own message.
# Warnings from the user's function are passed through unchanged.
run_user_function <- function(fun, params, name, r = NULL, tm = NULL) {
  tryCatch(
    fun(params),
    error = function(e) {
      stop(
        sprintf(
          "Error produced within user-defined %s function%s: %s",
          name,
          user_function_location(r, tm),
          conditionMessage(e)
        ),
        call. = FALSE
      )
    }
  )
}

# Capitalize the first letter of a description, e.g. "stage abundances"
capitalize_first <- function(text) {
  paste0(toupper(substring(text, 1, 1)), substring(text, 2))
}

# Format dimensions for messages, e.g. c(2, 3) -> "2 x 3"
format_dimensions <- function(dimensions) {
  paste(dimensions, collapse = " x ")
}

# "1 value is" / "2 values are"
count_values <- function(n) {
  if (n == 1) "1 value is" else sprintf("%s values are", n)
}

# Check a result returned by a user-defined function. `expected_dim` is the
# expected length (for a vector) or dimensions (for a matrix or array); `what`
# describes the result in lower case and plural, e.g. "stage abundances".
# Stops when the result is NULL, not numeric, the wrong size or shape, or
# contains non-finite or negative values. `value_index` optionally limits the
# value checks to those (linear) indices, e.g. occupied populations; the size
# and shape are always checked in full. Returns the result, with a plain
# vector of the right length given the expected dimensions.
check_user_result <- function(
  x,
  expected_dim,
  what,
  name,
  r = NULL,
  tm = NULL,
  value_index = NULL
) {
  location <- user_function_location(r, tm)
  source <- sprintf("returned by user-defined %s function%s", name, location)
  if (is.null(x)) {
    stop(
      sprintf(
        "User-defined %s function%s returned NULL instead of %s. Check that the function returns a value.",
        name,
        location,
        what
      ),
      call. = FALSE
    )
  }
  if (!is.numeric(x)) {
    stop(
      sprintf(
        "%s %s are not numeric (class: %s)",
        capitalize_first(what),
        source,
        paste(class(x), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  expected_length <- prod(expected_dim)
  if (length(x) != expected_length) {
    stop(
      sprintf(
        "%s %s have length %s, expected %s%s",
        capitalize_first(what),
        source,
        length(x),
        expected_length,
        if (length(expected_dim) > 1) {
          sprintf(" (%s)", format_dimensions(expected_dim))
        } else {
          ""
        }
      ),
      call. = FALSE
    )
  }
  if (length(expected_dim) > 1) {
    if (is.null(dim(x))) {
      dim(x) <- expected_dim
    } else if (
      length(dim(x)) != length(expected_dim) || any(dim(x) != expected_dim)
    ) {
      stop(
        sprintf(
          "%s %s have dimensions %s, expected %s",
          capitalize_first(what),
          source,
          format_dimensions(dim(x)),
          format_dimensions(expected_dim)
        ),
        call. = FALSE
      )
    }
  }
  values <- if (is.null(value_index)) x else x[value_index]
  non_finite <- sum(!is.finite(values))
  if (non_finite > 0) {
    stop(
      sprintf(
        "Non-finite %s %s: %s NA, NaN or Inf",
        what,
        source,
        count_values(non_finite)
      ),
      call. = FALSE
    )
  }
  negative <- sum(values < 0)
  if (negative > 0) {
    stop(
      sprintf(
        "Negative %s %s: %s below zero",
        what,
        source,
        count_values(negative)
      ),
      call. = FALSE
    )
  }
  x
}

# Check that a user-defined function kept the number of individuals in each
# stage (rows of the stages x populations matrices) unchanged, as dispersal
# should. Stops listing every stage whose total changed.
check_conservation <- function(before, after, name, r = NULL, tm = NULL) {
  totals_before <- rowSums(before)
  totals_after <- rowSums(after)
  tolerance <- sqrt(.Machine$double.eps) * pmax(1, abs(totals_before))
  changed <- which(abs(totals_after - totals_before) > tolerance)
  if (length(changed)) {
    stop(
      sprintf(
        "Number of individuals changed by user-defined %s function%s: %s. Dispersal should move individuals between populations, not add or remove them.",
        name,
        user_function_location(r, tm),
        paste(
          sprintf(
            "stage %s went from %s to %s",
            changed,
            format(totals_before[changed], trim = TRUE),
            format(totals_after[changed], trim = TRUE)
          ),
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }
  invisible(NULL)
}
