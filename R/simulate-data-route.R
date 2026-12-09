# Generating data through bmm's own `simulate_data()`, for the models no
# adapter takes. An adapter, where there is one, goes first.

# Whether the loaded bmm can simulate this model: it exports `simulate_data()`
# and some class of the model has a method. The version classes have none of
# their own, so S3 dispatch is repeated over the whole class vector; bmm's
# default method, which only refuses, never counts.
simulate_data_available <- function(model) {
  if (!bmm_exports("simulate_data")) {
    return(FALSE)
  }
  any(vapply(class(model), function(cl) {
    !is.null(utils::getS3method(
      "simulate_data", cl,
      optional = TRUE, envir = asNamespace("bmm")
    ))
  }, logical(1)))
}

# The generator a call without `generator` uses: the model's adapter, else
# the route, else `NULL`.
default_generator <- function(model) {
  generator_for(model) %||%
    if (simulate_data_available(model)) generate_simulate_data
}

# What a result records as the default generator's source, and what a stored
# simulation is compared with; `NA` when the model has none.
generator_label <- function(model) {
  if (!is.na(adapter_name(model))) {
    return(paste0("adapter:", adapter_name(model)))
  }
  if (simulate_data_available(model)) "bmm::simulate_data" else NA_character_
}

# A seam: a test replaces it with a stand-in for bmm's function.
bmm_simulate_data <- function() {
  bmm_fun("simulate_data")
}

# The route's generator, called by the engine like an adapter but handed the
# subject's values on the link scale: a softmax term and a `tau` have no
# natural scale to convert to, and `scale = "link"` is what bmm takes. It
# returns bmm's frame whole, the design's columns first and the responses
# after them, so the engine does not bind the design a second time.
generate_simulate_data <- function(pars, n_trials, model, trial_design = NULL) {
  simulate_data <- bmm_simulate_data()
  expected <- if (is.null(trial_design)) n_trials else nrow(trial_design)
  rows <- rlang::try_fetch(
    if (is.null(trial_design)) {
      simulate_data(model, pars, scale = "link", n_trials = n_trials)
    } else {
      simulate_data(model, pars, design = trial_design, scale = "link")
    },
    error = function(cnd) {
      cli::cli_abort(
        c(
          "{.fn bmm::simulate_data} could not simulate a model of class \\
           {.cls {class(model)}}.",
          i = "bmm's {.arg design} is {.arg trial_design} here (one \\
               subject's rows), and its {.arg pars} are this subject's \\
               values on the link scale."
        ),
        parent = cnd, call = NULL
      )
    }
  )
  if (is.data.frame(rows) && nrow(rows) != expected) {
    dropped <- attr(rows, "dropped_rows")
    cli::cli_abort(
      c(
        "{.fn bmm::simulate_data} returned {nrow(rows)} row{?s} for a \\
         design of {expected}.",
        if (length(dropped) > 0L) {
          c(i = "It dropped {cli::qty(length(dropped))}row{?s} {dropped}; \\
                 bmmtools needs every design row.")
        }
      ),
      call = NULL
    )
  }
  missing_cols <- setdiff(names(trial_design), names(rows))
  if (is.data.frame(rows) && length(missing_cols) > 0L) {
    cli::cli_abort(
      c(
        "{.fn bmm::simulate_data} returned no \\
         {cli::qty(length(missing_cols))}column{?s} {.val {missing_cols}} \\
         for a model of class {.cls {class(model)}}.",
        i = "Every column of {.arg trial_design} has to come back with \\
             the generated responses."
      ),
      call = NULL
    )
  }
  for (name in c("simulate_pars", "simulate_call", "dropped_rows")) {
    attr(rows, name) <- NULL
  }
  rows
}
