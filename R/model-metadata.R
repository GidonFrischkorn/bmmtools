# Everything bmmtools knows about a bmm model object is read in this file,
# so that a change inside the object reaches one place. The installed bmm
# decides how: through `bmm::model_spec()` where bmm exports it (from 1.5.0),
# which is bmm's contract with the packages that build on it, and from the
# fields of the object otherwise.
#
# A model the specification cannot describe is an error, not a reason to read
# its fields instead: a second path would hide a change in bmm's contract.

# Asked at every call and about the export, not the version: a development
# build of bmm carries the same version number with and without
# `model_spec()`. A test sets the backend here.
model_backend <- function() {
  if (bmm_exports("model_spec")) "spec" else "fields"
}

# bmm before 1.5.0 exports no `model_spec()`, so a literal `bmm::model_spec`
# would name a missing export there: looked up at call time. A test puts its
# own specification here.
bmm_model_spec <- function(model) {
  getExportedValue("bmm", "model_spec")(model)
}

# what model_metadata() returned, by backend and by a hash of the model
metadata_store <- new.env(parent = emptyenv())

# How many models the store keeps before it is emptied; a test lowers it.
metadata_store_size <- function() {
  100L
}

# The same named list whichever way the model is read. Nothing is written to
# the model, because the fit cache and a plan's hash are taken over the
# object; the result is kept under a hash of the model instead, since a
# likelihood reads its model at every evaluation.
model_metadata <- function(model) {
  backend <- model_backend()
  key <- paste(backend, rlang::hash(model))
  known <- metadata_store[[key]]
  if (!is.null(known)) {
    return(known)
  }
  out <- if (identical(backend, "spec")) {
    metadata_from_spec(read_model_spec(model), model)
  } else {
    metadata_from_fields(model)
  }
  if (length(metadata_store) >= metadata_store_size()) {
    rm(list = ls(metadata_store, all.names = TRUE), envir = metadata_store)
  }
  assign(key, out, envir = metadata_store)
  out
}

# bmm's specification of a model, or bmm's error under one that names the
# model's classes.
read_model_spec <- function(model) {
  rlang::try_fetch(
    bmm_model_spec(model),
    error = function(cnd) {
      cli::cli_abort(
        c(
          "{.arg model} can't be read through bmm's {.fn model_spec}.",
          i = "It has the class{?es} {.cls {class(model)}}. \\
               Build the model with its bmm constructor."
        ),
        parent = cnd, call = NULL
      )
    }
  )
}

# The backend for a bmm without `model_spec()`. It needs no bmm and works on
# any list, so the score layer can read a model without bmm installed.
metadata_from_fields <- function(model) {
  version <- string_or_na(model$version)
  # bmm 1.4 writes the string "NA" into a model without versions
  if (version %in% c("NA", "")) {
    version <- NA_character_
  }
  list(
    backend = "fields",
    contract_version = NA_character_,
    name = string_or_na(model$name),
    version = version,
    # lists, never character vectors: a grid compares a stored link table
    # with identical()
    links = model$links %||% list(),
    fixed = model$fixed_parameters %||% list(),
    alternatives = lapply(model$alternative_parameters, as.character),
    resp_vars = model$resp_vars %||% list(),
    other_vars = model$other_vars %||% list(),
    variable_precision = isTRUE(model$variable_precision),
    regex = isTRUE(attr(model, "regex")),
    regex_vars = attr(model, "regex_vars") %||% character(),
    trial_level = isTRUE(model$other_vars$trial_level),
    # bmm marks a model whose parameters are distributional ones
    prior_column = if (is.null(model$dpar_since)) "nlpar" else "dpar",
    functions = list(density = NA_character_, generator = NA_character_),
    prior_version = NA_character_
  )
}

# The backend over bmm's specification. It takes the specification as an
# argument so that a test can hand it one written out by hand, and the model
# for the four things the specification does not carry.
metadata_from_spec <- function(spec, model) {
  contract <- spec_contract_version(spec)
  check_spec_elements(spec, contract)

  p <- spec$parameters
  pars <- as.character(p$parameter)
  links <- stats::setNames(as.list(as.character(p$link)), pars)
  # of a custom m3 the specification lists the fixed `b` only; the
  # parameters its `links =` declares are in the object
  if (inherits(model, "m3_custom")) {
    declared <- model$links
    links <- c(links, declared[setdiff(names(declared), pars)])
  }
  is_fixed <- as.logical(p$fixed) %in% TRUE
  fixed <- stats::setNames(
    as.list(as.double(p$value[is_fixed])), pars[is_fixed]
  )
  groups <- as.character(p$alternative_group)
  groups <- unique(groups[!is.na(groups)])

  list(
    backend = "spec",
    contract_version = contract,
    name = string_or_na(spec$name),
    version = string_or_na(spec$version),
    # an empty table is list() on both backends, whatever names it carries
    links = if (length(links) > 0L) links else list(),
    fixed = if (length(fixed) > 0L) fixed else list(),
    alternatives = lapply(groups, function(group) {
      strsplit(group, "|", fixed = TRUE)[[1L]]
    }),
    resp_vars = spec$resp_vars,
    other_vars = spec$other_vars,
    # bmm documents that such a model is recognised by `tau`, not by a field
    variable_precision = "tau" %in% pars && inherits(model, "circular"),
    # two models that differ in `regex` alone have one specification
    regex = isTRUE(attr(model, "regex")),
    regex_vars = attr(model, "regex_vars") %||% character(),
    # no argument of a constructor, so not in the specification's other_vars
    trial_level = isTRUE(model$other_vars$trial_level),
    prior_column = if (is.null(model$dpar_since)) "nlpar" else "dpar",
    functions = list(
      density = string_or_na(spec$functions$density),
      generator = string_or_na(spec$functions$generator)
    ),
    prior_version = NA_character_
  )
}

# The contract version of a specification, or an error when it has none that
# reads as one. A major version above 1 is read as far as it can be, with one
# warning a session.
spec_contract_version <- function(spec) {
  contract <- if (is.list(spec)) spec$contract_version
  is_string <- is.character(contract) && length(contract) == 1L &&
    !is.na(contract)
  if (!is_string) {
    abort_spec_element("contract_version")
  }
  parsed <- tryCatch(package_version(contract), error = function(cnd) NULL)
  if (is.null(parsed)) {
    abort_spec_element("readable contract_version", contract)
  }
  if (parsed >= "2.0") {
    cli::cli_warn(
      c(
        "bmm's model contract is version {contract}; this bmmtools was \\
         written for 0.9 and 1.x.",
        i = "Update bmmtools."
      ),
      .frequency = "once",
      .frequency_id = "bmmtools_model_contract_version"
    )
  }
  contract
}

# Stops when the specification lacks an element the reader takes from it,
# naming the element, so that a changed contract is not read as an empty
# model.
check_spec_elements <- function(spec, contract) {
  for (element in c("parameters", "resp_vars", "other_vars")) {
    if (is.null(spec[[element]])) {
      abort_spec_element(element, contract)
    }
  }
  columns <- c("parameter", "link", "fixed", "value", "alternative_group")
  if (!is.data.frame(spec$parameters)) {
    abort_spec_element("parameters table", contract)
  }
  for (column in setdiff(columns, names(spec$parameters))) {
    abort_spec_element(paste0("parameters$", column), contract)
  }
  invisible(spec)
}

# One wording for every element a specification can lack. `contract` is
# `NULL` when the specification states no version to print.
abort_spec_element <- function(name, contract = NULL) {
  stated <- if (!is.null(contract)) " (contract version {contract})"
  cli::cli_abort(
    c(
      paste0(
        "bmm's specification of {.arg model} has no {name}", stated, "."
      ),
      i = "This bmmtools reads contract versions 0.9 and 1.x.",
      i = "Update bmmtools to a version that reads the installed bmm."
    ),
    call = NULL
  )
}

# The first element as a string, `NA` for `NULL` and for an empty vector:
# both backends meet names and versions that are absent.
string_or_na <- function(x) {
  if (length(x) == 0L) {
    return(NA_character_)
  }
  as.character(x[[1L]])
}

# The rest of the package asks the functions below, so that the names of the
# reader's elements stay in this file.
model_links <- function(model) {
  model_metadata(model)$links
}

model_resp_vars <- function(model) {
  model_metadata(model)$resp_vars
}

model_other_vars <- function(model) {
  model_metadata(model)$other_vars
}

model_response_columns <- function(model) {
  unlist(model_resp_vars(model), use.names = FALSE)
}

# A character entry names a column or a pattern for columns; a number or a
# flag is a setting of the model.
model_columns <- function(model) {
  info <- model_metadata(model)
  Filter(is.character, c(info$resp_vars, info$other_vars))
}

# A model without a display name is shown by its second class: the first is
# `bmmodel`.
model_display_name <- function(model) {
  name <- model_metadata(model)$name
  if (!is.na(name)) {
    return(name)
  }
  cls <- class(model)
  if (length(cls) >= 2L) cls[[2L]] else "unknown"
}

model_is_vp <- function(model) {
  model_metadata(model)$variable_precision
}
