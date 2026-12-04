# Reading a bmm model.
#
# Everything bmmtools knows about a bmm model object it learns here:
# its parameters and their links, the values of the fixed ones, the
# alternative groups, the columns it names, its version. The rest of the
# package asks the small readers at the end of this file and never reads
# a field of the model itself.
#
# There are two ways to read a model, and the installed bmm decides which
# is used:
#
# - "spec": bmm's own description of the model, `bmm::model_spec()`,
#   exported from bmm 1.5.0 on. It is bmm's contract with packages that
#   build on it, so a change inside the model object does not reach
#   bmmtools.
# - "fields": the fields of the model object, read as bmmtools read them
#   before `model_spec()` existed. This is what a bmm without
#   `model_spec()` gets, CRAN's 1.4 included, and it behaves there as it
#   always did.
#
# A model the specification cannot describe is an error, not a reason to
# read its fields instead: a silent second path would hide the very
# change in bmm's contract that this file exists to notice.

#' Which of the two ways a model is read
#'
#' Decided by what the installed bmm exports and asked at every call, so
#' that a session in which bmm is replaced is read correctly. The version
#' number is no guide: bmm's development version carried the same number
#' before and after it gained `model_spec()`.
#'
#' @return `"spec"` or `"fields"`.
#' @noRd
model_backend <- function() {
  if (bmm_exports("model_spec")) "spec" else "fields"
}

#' bmm's specification of a model
#'
#' The one call of `bmm::model_spec()` in the package. Looked up at call
#' time, as [bmm_fun()] looks its functions up, because the bmm on CRAN
#' before 1.5.0 has no such export.
#' @noRd
bmm_model_spec <- function(model) {
  getExportedValue("bmm", "model_spec")(model)
}

# The results of model_metadata(), by backend and by the model's content.
metadata_store <- new.env(parent = emptyenv())

#' Forget every model read so far
#' @noRd
reset_model_metadata <- function() {
  rm(list = ls(metadata_store, all.names = TRUE), envir = metadata_store)
  invisible(NULL)
}

#' What bmmtools reads from a bmm model
#'
#' The same elements whichever way the model is read:
#'
#' - `backend`: `"spec"` or `"fields"`.
#' - `contract_version`: that of bmm's specification, `NA` on `"fields"`.
#' - `name`: the display name, `NA` when the model has none.
#' - `version`: the version, `NA` when the model names none.
#' - `links`: a named list, parameter to link name, in bmm's order.
#' - `fixed`: a named list, fixed parameter to its value on the link
#'   scale.
#' - `alternatives`: bmm's groups of alternative parameters, as they are;
#'   `list()` when there are none.
#' - `resp_vars`, `other_vars`: named lists, as bmm gives them.
#' - `variable_precision`: whether a circular model draws its precision.
#' - `regex`, `regex_vars`: whether the model's column arguments are
#'   regular expressions, and which of them may be.
#' - `trial_level`: whether the data are one row per trial.
#' - `prior_column`: `"nlpar"` or `"dpar"`, the column of a brms prior
#'   that names a parameter of this model.
#' - `functions`: bmm's `density` and `generator` for the model, `NA` on
#'   `"fields"`.
#' - `prior_version`: `NA`; kept for the version of a model's default
#'   priors once bmm names one.
#'
#' `links` and `fixed` are lists and never character vectors, because a
#' grid's record stores the link table and compares it with
#' `identical()`.
#'
#' The model is not touched: nothing is written to it and no attribute is
#' set on it, since the fit cache and a plan's hash are taken over the
#' object. The result is kept instead under the backend and a hash of
#' the model, so a second read of the same model costs a hash and a
#' lookup. That matters in a likelihood, which reads its model once per
#' evaluation, where `bmm::model_spec()` takes milliseconds. The store is
#' emptied when it is full.
#'
#' @param model A `bmmodel`.
#' @return A named list.
#' @noRd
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
    reset_model_metadata()
  }
  assign(key, out, envir = metadata_store)
  out
}

#' How many models the store keeps before it is emptied
#' @noRd
metadata_store_size <- function() {
  100L
}

#' bmm's specification of a model, or the error that names the model
#'
#' No second path: a model `bmm::model_spec()` cannot read is refused
#' with bmm's own error under ours.
#' @noRd
read_model_spec <- function(model) {
  rlang::try_fetch(
    bmm_model_spec(model),
    error = function(cnd) {
      cli::cli_abort(
        c(
          "Can't read this model through bmm's {.fn model_spec}.",
          i = "It has the class{?es} {.cls {class(model)}}. \\
               Build the model with its bmm constructor."
        ),
        parent = cnd, call = NULL
      )
    }
  )
}

#' A model read from the fields of the object
#'
#' The reads bmmtools made before bmm had a specification, gathered in
#' one place and not changed: with a bmm that has no `model_spec()` the
#' package behaves as it did. It needs no bmm and works on any list.
#'
#' `version`: bmm 1.4 writes the string `"NA"` into a model without
#' versions, and `NULL`, `NA` and `""` name none either.
#' `prior_column`: bmm 1.5.0 marks a model whose parameters are
#' distributional ones with `dpar_since`.
#'
#' @return The list [model_metadata()] describes.
#' @noRd
metadata_from_fields <- function(model) {
  list(
    backend = "fields",
    contract_version = NA_character_,
    name = string_or_na(model$name),
    version = stated_version(model$version),
    links = model$links %||% list(),
    fixed = model$fixed_parameters %||% list(),
    alternatives = lapply(model$alternative_parameters, as.character),
    resp_vars = model$resp_vars %||% list(),
    other_vars = model$other_vars %||% list(),
    variable_precision = isTRUE(model$variable_precision),
    regex = isTRUE(attr(model, "regex")),
    regex_vars = attr(model, "regex_vars") %||% character(),
    trial_level = isTRUE(model$other_vars$trial_level),
    prior_column = if (is.null(model$dpar_since)) "nlpar" else "dpar",
    functions = list(density = NA_character_, generator = NA_character_),
    prior_version = NA_character_
  )
}

#' A model read from bmm's specification of it
#'
#' A function of the specification and the model object, so that it can
#' be given a specification written out by hand. Parameters, links, fixed
#' values, alternative groups, `resp_vars`, `other_vars`, the version and
#' the name are the specification's. Four things the specification does
#' not carry are read from the object, here and nowhere else:
#'
#' - whether the column arguments are regular expressions (the `regex`
#'   and `regex_vars` attributes); two models that differ in nothing else
#'   have the same specification;
#' - the parameters a custom `m3` declares through `links =`, of which
#'   the specification lists the fixed `b` only; they are appended after
#'   the specification's own;
#' - `other_vars$trial_level`, which is no argument of a constructor and
#'   so is left out of the specification's `other_vars`;
#' - `dpar_since`, which decides the prior column.
#'
#' Variable precision is not read from the object: bmm documents that
#' such a model is recognised by `tau` among its parameters.
#'
#' What differs from [metadata_from_fields()] on the same model: `m3`
#' gains its fixed `b` in `links` (`"identity"`); the response-time
#' models (`ddm`, `cswald`, `ezdm`) lose the fixed `mu`, which bmm keeps
#' in the object without declaring it a parameter; `mpt` loses an
#' internal `link` entry of `other_vars`.
#'
#' @param spec What `bmm::model_spec()` returned.
#' @param model The model it describes.
#' @return The list [model_metadata()] describes.
#' @noRd
metadata_from_spec <- function(spec, model) {
  contract <- spec_contract_version(spec)
  check_spec_elements(spec, contract)

  p <- spec$parameters
  pars <- as.character(p$parameter)
  links <- stats::setNames(as.list(as.character(p$link)), pars)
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
    links = plain_if_empty(links),
    fixed = plain_if_empty(fixed),
    alternatives = lapply(groups, function(group) {
      strsplit(group, "|", fixed = TRUE)[[1L]]
    }),
    resp_vars = spec$resp_vars,
    other_vars = spec$other_vars,
    variable_precision = "tau" %in% pars && inherits(model, "circular"),
    regex = isTRUE(attr(model, "regex")),
    regex_vars = attr(model, "regex_vars") %||% character(),
    trial_level = isTRUE(model$other_vars$trial_level),
    prior_column = if (is.null(model$dpar_since)) "nlpar" else "dpar",
    functions = list(
      density = string_or_na(spec$functions$density),
      generator = string_or_na(spec$functions$generator)
    ),
    prior_version = NA_character_
  )
}

#' The contract version of a specification, checked
#'
#' bmmtools was written for the versions 0.9 and 1.x. A later major
#' version is read as far as it can be, with one warning per session; a
#' specification without a version that reads as one is refused.
#' @noRd
spec_contract_version <- function(spec) {
  contract <- if (is.list(spec)) spec$contract_version
  is_string <- is.character(contract) && length(contract) == 1L &&
    !is.na(contract)
  if (!is_string) {
    abort_spec_element("contract_version", "NA")
  }
  parsed <- tryCatch(package_version(contract), error = function(cnd) NULL)
  if (is.null(parsed)) {
    abort_spec_element("readable contract_version", contract)
  }
  if (parsed >= "2.0") {
    cli::cli_warn(
      "bmm's model contract is version {contract}; this bmmtools was \\
       written for 0.9 and 1.x.",
      .frequency = "once",
      .frequency_id = "bmmtools_model_contract_version"
    )
  }
  contract
}

#' Refuse a specification that lacks what bmmtools reads from it
#' @noRd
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

#' @noRd
abort_spec_element <- function(name, contract) {
  cli::cli_abort(
    c(
      "bmm's model specification has no {name} \\
       (contract version {contract}).",
      i = "This bmmtools reads contract versions 0.9 and 1.x."
    ),
    call = NULL
  )
}

#' The version a `$version` field states, `NA` when it states none
#' @noRd
stated_version <- function(version) {
  version <- string_or_na(version)
  if (is.na(version) || version %in% c("NA", "")) {
    return(NA_character_)
  }
  version
}

#' The first element as a string, `NA` for nothing
#' @noRd
string_or_na <- function(x) {
  if (length(x) == 0L) {
    return(NA_character_)
  }
  as.character(x[[1L]])
}

#' `list()` for an empty list, whatever names it carries
#'
#' So that a model without parameters gives the same empty table on both
#' backends.
#' @noRd
plain_if_empty <- function(x) {
  if (length(x) == 0L) list() else x
}

# The readers ---------------------------------------------------------------
#
# What the rest of the package calls. Each returns what the field it
# replaces returned.

#' A model's link table: a named list, parameter to link name
#' @noRd
model_links <- function(model) {
  model_metadata(model)$links
}

#' A model's response variables, a named list
#' @noRd
model_resp_vars <- function(model) {
  model_metadata(model)$resp_vars
}

#' A model's other variables, a named list
#' @noRd
model_other_vars <- function(model) {
  model_metadata(model)$other_vars
}

#' The names of a model's response columns
#' @noRd
model_response_columns <- function(model) {
  unlist(model_resp_vars(model), use.names = FALSE)
}

#' The entries of a model that name columns: every character one
#' @noRd
model_columns <- function(model) {
  info <- model_metadata(model)
  Filter(is.character, c(info$resp_vars, info$other_vars))
}

#' A model's version, `NA` when it names none
#' @noRd
model_version <- function(model) {
  model_metadata(model)$version
}

#' The name a model is printed under
#'
#' Its display name, else its second class (the first is `bmmodel`), else
#' `"unknown"`.
#' @noRd
model_display_name <- function(model) {
  name <- model_metadata(model)$name
  if (!is.na(name)) {
    return(name)
  }
  cls <- class(model)
  if (length(cls) >= 2L) cls[[2L]] else "unknown"
}

#' Whether a circular model has variable precision
#' @noRd
model_is_vp <- function(model) {
  model_metadata(model)$variable_precision
}

#' The column arguments a model gives as regular expressions
#'
#' Empty unless the model was built with `regex = TRUE`.
#' @noRd
model_regex_vars <- function(model) {
  info <- model_metadata(model)
  if (info$regex) info$regex_vars else character()
}

#' Whether a model's data are one row per trial
#' @noRd
model_is_trial_level <- function(model) {
  model_metadata(model)$trial_level
}
