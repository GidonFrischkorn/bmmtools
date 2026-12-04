# A hand-built bmm model for tests that need no bmm.
#
# bmmtools reads a model through bmm's `model_spec()` where bmm has it,
# and `model_spec()` refuses an object without the fields a constructor
# writes. So a test model carries the eleven fields every model of bmm
# 1.4 and of bmm 1.5.0 carries (`stub_fields()`), and no other unless the
# test asks for one: a stub that passed where a real model would not, or
# that carried what a real model lacks, would test the stub.
# test-model-metadata.R holds the stub to both.
#
# `parameters` are the parameters the model declares, as names; bmm
# stores a description under each. A fixed parameter is declared, has a
# value in `fixed` and usually a link. A model with variable precision is
# one that declares `tau`: bmm's specification has no flag for it.
# `...` adds fields a real model carries only sometimes, such as
# `dpar_since = "1.5.0"` or `variable_precision = TRUE`.
#
# Nothing here is called from a mock fitter: a fitter whose environment
# is the package namespace would not find it in an installed package.

stub_fields <- function() {
  c(
    "resp_vars", "other_vars", "domain", "task", "name", "citation",
    "version", "requirements", "parameters", "links", "fixed_parameters"
  )
}

stub_bmmodel <- function(parameters,
                         links,
                         fixed = list(),
                         resp_vars = list(),
                         other_vars = list(),
                         class = "bmmodel",
                         version = "NA",
                         name = "toy",
                         alternatives = NULL,
                         ...) {
  parameters <- as.character(parameters)
  model <- list(
    resp_vars = resp_vars,
    other_vars = other_vars,
    domain = "Testing",
    task = "None",
    name = name,
    citation = "",
    version = version,
    requirements = "",
    parameters = stats::setNames(
      as.list(paste("The parameter", parameters)), parameters
    ),
    links = links,
    fixed_parameters = fixed
  )
  if (!is.null(alternatives)) {
    model$alternative_parameters <- alternatives
  }
  model <- c(model, list(...))
  structure(model, class = unique(c("bmmodel", class)))
}
