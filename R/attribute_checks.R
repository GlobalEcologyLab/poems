# Internal helpers for detecting model attributes, aliases, and sample columns
# that are set but never read. See ?poems for the `poems.unused_attributes`
# option that controls how these checks are reported.

# Names that the package itself attaches to models for internal bookkeeping
.internal_attached_names <- c(
  "sample_model_names",
  "sample_generative_names",
  "warnings"
)

# Process hooks that take a user-defined function (optionally in a list)
.transformation_hooks <- c("translocation", "harvest", "mortality")

# Resolve the reporting level for unused attribute checks.
# `default` is used when the option is not set.
unused_attribute_level <- function(default = "warn") {
  level <- getOption("poems.unused_attributes", default)
  if (
    !is.character(level) ||
      length(level) != 1 ||
      !level %in% c("warn", "error", "silent")
  ) {
    stop(
      "Option poems.unused_attributes must be one of \"warn\", \"error\" or \"silent\"",
      call. = FALSE
    )
  }
  level
}

# Report messages at the configured level
report_unused <- function(messages, default = "warn") {
  messages <- unique(messages)
  if (!length(messages)) {
    return(invisible(NULL))
  }
  level <- unused_attribute_level(default)
  if (level == "silent") {
    return(invisible(NULL))
  }
  text <- paste(messages, collapse = "\n")
  if (level == "error") {
    stop(text, call. = FALSE)
  }
  warning(text, call. = FALSE)
  invisible(NULL)
}

# Root of an attribute path, e.g. "harvest$harvest_max" -> "harvest"
attribute_root <- function(attribute) {
  sub("[$[].*$", "", attribute)
}

# Suggest the closest candidate for a name: first a nested path ending in the
# same name (e.g. "harvest$harvest_max_n" for "harvest_max_n"), then the
# nearest name by edit distance.
suggest_attribute_name <- function(name, candidates) {
  candidates <- unique(as.character(candidates))
  candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
  candidates <- setdiff(candidates, name)
  if (!length(candidates)) {
    return(NULL)
  }
  tails <- sub("^.*\\$", "", candidates)
  nested_hit <- candidates[tails == name & grepl("$", candidates, fixed = TRUE)]
  if (length(nested_hit)) {
    return(nested_hit[1])
  }
  distances <- as.vector(utils::adist(name, candidates, ignore.case = TRUE))
  max_distance <- max(2, nchar(name) %/% 4)
  if (min(distances) <= max_distance) {
    return(candidates[which.min(distances)])
  }
  NULL
}

# Format a "Did you mean" clause for a message (empty when no suggestion)
did_you_mean <- function(name, candidates) {
  suggestion <- suggest_attribute_name(name, candidates)
  if (is.null(suggestion)) {
    return("")
  }
  if (grepl("$", suggestion, fixed = TRUE)) {
    return(sprintf(
      " Did you mean `%s`? If so, add an alias, e.g. attribute_aliases = list(%s = \"%s\").",
      suggestion,
      name,
      suggestion
    ))
  }
  sprintf(" Did you mean `%s`?", suggestion)
}

# Nested paths of the non-function elements inside list-valued process hooks,
# e.g. "harvest$harvest_max". Used as suggestion candidates.
nested_hook_paths <- function(model, hooks) {
  paths <- character(0)
  for (hook in hooks) {
    value <- tryCatch(model$get_attribute(hook), error = function(e) NULL)
    if (is.list(value) && any(vapply(value, is.function, logical(1)))) {
      element_names <- names(value)[!vapply(value, is.function, logical(1))]
      element_names <- element_names[!is.na(element_names) & nzchar(element_names)]
      paths <- c(paths, paste0(hook, "$", element_names))
    }
  }
  paths
}

# Names of the user-defined processes listed in a model's simulation order
user_process_names <- function(model) {
  simulation_order <- tryCatch(
    model$get_attribute("simulation_order"),
    error = function(e) NULL
  )
  if (is.null(simulation_order)) {
    return(character(0))
  }
  setdiff(
    simulation_order,
    c("transition", "translocation", "harvest", "mortality", "dispersal", "results")
  )
}

#' Check a population model for values the population simulator will not read
#'
#' Internal pre-run check, used by \code{\link{population_simulator}} (for a
#' \code{\link{PopulationModel}} without a template) and by
#' \code{\link{SimulationManager}} (on the first sample model). It reports:
#' \itemize{
#'   \item aliases whose target is not a model attribute or a user-defined
#'     process in \code{simulation_order}, and aliases that hide an attribute
#'     of the same name;
#'   \item values that were attached to the model by \code{set_attributes}
#'     (because their name matched no attribute or alias) and that the
#'     simulator never reads;
#'   \item \code{NA} placeholders left inside the list of a user-defined
#'     process function (e.g. \code{harvest = list(fn, harvest_max_n = NA)});
#'   \item process lists that contain no function (always an error).
#' }
#' @param model A \code{\link{PopulationModel}} object.
#' @return \code{NULL} invisibly. Problems are reported as warnings or errors
#'   according to the \code{poems.unused_attributes} option.
#' @noRd
check_population_model_inputs <- function(model) {
  errors <- character(0)
  messages <- character(0)
  user_processes <- user_process_names(model)
  hooks <- c(.transformation_hooks, user_processes)

  # Process lists must contain a function
  for (hook in hooks) {
    value <- tryCatch(model$get_attribute(hook), error = function(e) NULL)
    if (
      is.list(value) &&
        length(value) &&
        !any(vapply(value, is.function, logical(1)))
    ) {
      errors <- c(
        errors,
        sprintf(
          "`%s` is a list but contains no function. A user-defined process must be a function, or a list containing one function plus its extra parameters, e.g. %s = list(my_function, rate = 0.1). If you set values into it through aliases (e.g. \"%s$rate\"), set the function first.",
          hook,
          hook,
          hook
        )
      )
    }
  }
  if (length(errors)) {
    stop(paste(errors, collapse = "\n"), call. = FALSE)
  }

  # NA placeholders that nothing filled in
  for (hook in c(hooks, "dispersal", "density_dependence")) {
    value <- tryCatch(model$get_attribute(hook), error = function(e) NULL)
    if (is.list(value) && any(vapply(value, is.function, logical(1)))) {
      for (element in names(value)) {
        element_value <- value[[element]]
        if (
          !is.na(element) &&
            nzchar(element) &&
            !is.function(element_value) &&
            length(element_value) == 1 &&
            is.atomic(element_value) &&
            is.na(element_value)
        ) {
          messages <- c(
            messages,
            sprintf(
              "`%s$%s` is still NA when the simulation starts, so the %s function will receive NA. Set it directly, or sample it by adding an alias (e.g. attribute_aliases = list(%s = \"%s$%s\")) and a matching sample column.",
              hook,
              element,
              hook,
              element,
              hook,
              element
            )
          )
        }
      }
    }
  }

  # Aliases that point nowhere the simulator reads, or that hide an attribute
  known_roots <- c(model$model_attributes, names(model), user_processes)
  alias_reported_roots <- character(0)
  aliases <- model$attribute_aliases
  for (alias in names(aliases)) {
    target <- aliases[[alias]]
    if (!is.character(target) || length(target) != 1 || !nzchar(alias)) {
      next
    }
    root <- attribute_root(target)
    if (!root %in% known_roots) {
      alias_reported_roots <- c(alias_reported_roots, root)
      messages <- c(
        messages,
        sprintf(
          "Alias `%s` points to `%s`, but `%s` is not a PopulationModel attribute or a process in simulation_order, so values set through the alias are attached and population_simulator will never read them.%s",
          alias,
          target,
          root,
          did_you_mean(root, c(model$model_attributes, user_processes))
        )
      )
    } else if (alias != target && alias %in% model$model_attributes) {
      messages <- c(
        messages,
        sprintf(
          "Alias `%s` has the same name as the PopulationModel attribute `%s`, so setting `%s` sets `%s` instead, and the attribute itself can no longer be set by name.",
          alias,
          alias,
          alias,
          target
        )
      )
    }
  }

  # Values attached implicitly that the simulator never reads
  attached_names <- model$implicitly_attached()
  if (!is.null(model$template_model)) {
    attached_names <- unique(c(
      attached_names,
      model$template_model$implicitly_attached()
    ))
  }
  unused <- setdiff(
    attached_names,
    c(.internal_attached_names, user_processes, alias_reported_roots)
  )
  if (length(unused)) {
    candidates <- c(
      model$model_attributes,
      names(model$attribute_aliases),
      nested_hook_paths(model, c(hooks, "dispersal", "density_dependence"))
    )
    for (name in unused) {
      messages <- c(
        messages,
        sprintf(
          "`%s` was set on the model, but it is not a PopulationModel attribute or alias, so it was attached and population_simulator will never read it.%s A value needed by a user-defined function belongs inside that function's list, e.g. harvest = list(my_function, %s = ...).",
          name,
          did_you_mean(name, candidates),
          name
        )
      )
    }
  }

  report_unused(messages, default = "warn")
}
