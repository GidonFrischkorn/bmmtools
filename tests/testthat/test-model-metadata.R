# Tests for the reader of bmm models (R/model-metadata.R).
#
# A model is read in one of two ways: from bmm's `model_spec()` where the
# installed bmm exports it (bmm 1.5.0), from the fields of the object
# otherwise. The expected values of the tests that give the reader a
# written-out specification or a hand-built model are worked out from
# what the reader is to return, not taken from a run of it. The tests
# that need `bmm::model_spec()` skip on a bmm without it; the tests that
# force the field reader run on every bmm.

# helpers ------------------------------------------------------------------

skip_if_no_model_spec <- function() {
  testthat::skip_if_not_installed("bmm")
  testthat::skip_if_not(
    "model_spec" %in% getNamespaceExports("bmm"),
    "bmm does not export model_spec()"
  )
}

# empty the store before a test and after it, so that no test reads what
# another one, or a mock of bmm's specification, left there
local_clean_store <- function(env = parent.frame()) {
  reset_model_metadata()
  withr::defer(reset_model_metadata(), envir = env)
}

metadata_names <- function() {
  c(
    "backend", "contract_version", "name", "version", "links", "fixed",
    "alternatives", "resp_vars", "other_vars", "variable_precision",
    "regex", "regex_vars", "trial_level", "prior_column", "functions",
    "prior_version"
  )
}

# A specification written out by hand, in the layout bmm documents:
# `d` is free, `a` and `b` are alternatives of each other, `s` is fixed
# at 0.5 on its link scale.
toy_spec <- function() {
  structure(
    list(
      name = "Toy model",
      package = "bmm",
      version = "two",
      parameters = data.frame(
        parameter = c("d", "a", "b", "s"),
        description = c("first", "second", "third", "scale"),
        link = c("identity", "log", "identity", "log"),
        fixed = c(FALSE, FALSE, FALSE, TRUE),
        value = c(NA, NA, NA, 0.5),
        alternative_group = c(NA, "a|b", "a|b", NA),
        softmax = FALSE
      ),
      resp_vars = list(response = "y"),
      other_vars = list(n_trials = "n", dist = "normal"),
      functions = list(density = "dtoy", generator = "rtoy"),
      contract_version = "0.9"
    ),
    class = c("bmm_model_spec", "list")
  )
}

# the model the toy specification describes, as far as the reader looks
# at the object itself
toy_model <- function(class = "bmmodel", ...) {
  stub_bmmodel(
    parameters = c("d", "a", "b", "s"),
    links = list(d = "identity", a = "log", b = "identity", s = "log"),
    fixed = list(s = 0.5),
    resp_vars = list(response = "y"),
    other_vars = list(n_trials = "n", dist = "normal"),
    alternatives = list(c("a", "b")),
    class = class, version = "two", name = "Toy model", ...
  )
}

# bmm's constructors in the shapes bmmtools meets them: every model and
# every version, with the regex, custom, variable-precision and
# one-row-per-trial variants. `dev` marks a call that needs bmm 1.5.0.
bmm_cases <- function() {
  two_trees <- function() {
    list(
      bmm::mpt_tree(
        "target", old ~ D + (1 - D) * g, new ~ (1 - D) * (1 - g)
      ),
      bmm::mpt_tree(
        "lure", old ~ (1 - D) * g, new ~ D + (1 - D) * (1 - g)
      )
    )
  }
  nt <- c("nt1", "nt2")
  ranks <- c("r1", "r2", "r3", "r4")
  m3_cats <- c("corr", "other", "npl")
  ez <- function(version, ...) {
    bmm::ezdm(..., n_upper = "nu", n_trials = "n", version = version)
  }
  rating <- function(version) {
    bmm::sdt_rating(response = ranks, stimulus = "stim", version = version)
  }
  both <- list(
    cswald_simple = function() {
      bmm::cswald(rt = "rt", response = "resp", version = "simple")
    },
    cswald_crisk = function() {
      bmm::cswald(rt = "rt", response = "resp", version = "crisk")
    },
    ddm = function() bmm::ddm(rt = "rt", response = "resp"),
    ezdm_3par = function() ez("3par", mean_rt = "mrt", var_rt = "vrt"),
    ezdm_4par = function() {
      ez("4par", mean_rt = c("mrt_u", "mrt_l"), var_rt = c("vrt_u", "vrt_l"))
    },
    imm_full = function() {
      bmm::imm(
        resp_error = "y", nt_features = nt, nt_distances = c("d1", "d2"),
        set_size = 3, version = "full"
      )
    },
    imm_bsc = function() {
      bmm::imm(
        resp_error = "y", nt_features = nt, nt_distances = c("d1", "d2"),
        set_size = "ss", version = "bsc"
      )
    },
    imm_abc = function() {
      bmm::imm(
        resp_error = "y", nt_features = nt, set_size = 3, version = "abc"
      )
    },
    imm_full_regex = function() {
      bmm::imm(
        resp_error = "y", nt_features = "nt", nt_distances = "d",
        set_size = "ss", regex = TRUE, version = "full"
      )
    },
    m3_ss = function() {
      bmm::m3(
        resp_cats = m3_cats, num_options = c(1, 4, 5),
        choice_rule = "simple", version = "ss"
      )
    },
    m3_cs = function() {
      bmm::m3(
        resp_cats = c("corr", "dist", "other", "distother", "npl"),
        num_options = c(1, 1, 4, 4, 5), choice_rule = "softmax",
        version = "cs"
      )
    },
    m3_custom = function() {
      bmm::m3(
        resp_cats = m3_cats, num_options = c("n_corr", "n_other", "n_npl"),
        choice_rule = "simple", version = "custom",
        links = list(c = "log", a = "log")
      )
    },
    mixture2p = function() bmm::mixture2p(resp_error = "y"),
    mixture3p = function() {
      bmm::mixture3p(resp_error = "y", nt_features = nt, set_size = 3)
    },
    mixture3p_col = function() {
      bmm::mixture3p(resp_error = "y", nt_features = nt, set_size = "ss")
    },
    mixture3p_regex = function() {
      bmm::mixture3p(
        resp_error = "y", nt_features = "nt", set_size = "ss", regex = TRUE
      )
    },
    mpt = function() bmm::mpt(two_trees(), tree_id = "item_type"),
    sdm = function() bmm::sdm(resp_error = "y"),
    sdt_cdp = function() bmm::sdt_cdp(stimulus = "stim", n_new = 3, n_old = 3),
    sdt_mafc = function() bmm::sdt_mafc(response = "y", n_trials = "n", m = 4),
    sdt_mafc_gumbel = function() {
      bmm::sdt_mafc(response = "y", n_trials = "n", m = 4, dist = "gumbel_min")
    },
    sdt_ranking = function() bmm::sdt_ranking(response = ranks, m = 4),
    sdt_ranking_col = function() bmm::sdt_ranking(response = ranks, m = "m"),
    sdt_ranking_normal = function() {
      bmm::sdt_ranking(response = ranks, m = 4, dist = "normal")
    },
    sdt_rating_standard = function() rating("standard"),
    sdt_rating_dpsdt = function() rating("dpsdt"),
    sdt_rating_metad = function() rating("metad"),
    sdt_yn = function() {
      bmm::sdt_yn(response = "y", stimulus = "stim", n_trials = "n")
    },
    sdt_yn_logistic = function() {
      bmm::sdt_yn(
        response = "y", stimulus = "stim", n_trials = "n", dist = "logistic"
      )
    }
  )
  dev <- list(
    mixture2p_simple = function() {
      bmm::mixture2p(resp_error = "y", version = "simple")
    },
    mixture2p_slot = function() {
      bmm::mixture2p(resp_error = "y", set_size = "ss", version = "slot")
    },
    mixture2p_slot_averaging = function() {
      bmm::mixture2p(
        resp_error = "y", set_size = "ss", version = "slot_averaging"
      )
    },
    mixture2p_simple_vp = function() {
      bmm::mixture2p(resp_error = "y", variable_precision = TRUE)
    },
    mixture3p_simple = function() {
      bmm::mixture3p(
        resp_error = "y", nt_features = nt, set_size = 3, version = "simple"
      )
    },
    mixture3p_slot = function() {
      bmm::mixture3p(
        resp_error = "y", nt_features = nt, set_size = "ss", version = "slot"
      )
    },
    mixture3p_slot_averaging = function() {
      bmm::mixture3p(
        resp_error = "y", nt_features = nt, set_size = "ss",
        version = "slot_averaging"
      )
    },
    mixture3p_simple_vp = function() {
      bmm::mixture3p(
        resp_error = "y", nt_features = nt, set_size = 3,
        variable_precision = TRUE
      )
    },
    imm_full_vp = function() {
      bmm::imm(
        resp_error = "y", nt_features = nt, nt_distances = c("d1", "d2"),
        set_size = 3, version = "full", variable_precision = TRUE
      )
    },
    sdm_laplace = function() bmm::sdm(resp_error = "y", activation = "laplace"),
    psychometric_function = function() {
      bmm::psychometric_function(
        response = "nc", intensity = "x", n_trials = "n", sigmoid = "weibull"
      )
    },
    psychometric_function_guess = function() {
      bmm::psychometric_function(
        response = "nc", intensity = "x", n_trials = "n",
        sigmoid = "weibull", guess = 0.5
      )
    },
    sdt_yn_trial = function() bmm::sdt_yn(response = "y", stimulus = "stim"),
    sdt_mafc_trial = function() bmm::sdt_mafc(response = "y", m = 4),
    sdt_rating_trial = function() {
      bmm::sdt_rating(response = "rating", stimulus = "stim", n_ratings = 6)
    },
    sdt_ranking_trial = function() bmm::sdt_ranking(response = "k", m = 4),
    mpt_trial = function() {
      bmm::mpt(two_trees(), tree_id = "item_type", response = "resp")
    }
  )
  list(both = both, dev = dev)
}

# every case as a built model; bmm's constructor messages are not the
# subject here
built_cases <- function() {
  cases <- bmm_cases()
  lapply(c(cases$both, cases$dev), function(build) {
    suppressWarnings(suppressMessages(build()))
  })
}

# which way a model is read ---------------------------------------------------

test_that("the backend is the specification exactly where bmm exports it", {
  asked <- character()
  local_mocked_bindings(bmm_exports = function(name, ...) {
    asked <<- c(asked, name)
    TRUE
  })
  expect_identical(model_backend(), "spec")
  local_mocked_bindings(bmm_exports = function(name, ...) FALSE)
  expect_identical(model_backend(), "fields")
  # it asks about the function it is going to call
  expect_identical(asked, "model_spec")
})

test_that("the backend follows the installed bmm", {
  skip_if_not_installed("bmm")
  expected <- if ("model_spec" %in% getNamespaceExports("bmm")) {
    "spec"
  } else {
    "fields"
  }
  expect_identical(model_backend(), expected)
})

test_that("without bmm the backend is the fields", {
  ask <- bmm_exports
  local_mocked_bindings(
    # what bmm_exports() answers for a package that is not installed
    bmm_exports = function(name, ...) ask(name, package = "notAPackageAnywhere")
  )
  expect_identical(model_backend(), "fields")
})

# metadata_from_spec() on a specification written out by hand -----------------

test_that("a specification becomes the reader's list", {
  out <- metadata_from_spec(toy_spec(), toy_model())

  expect_named(out, metadata_names())
  expect_identical(out$backend, "spec")
  expect_identical(out$contract_version, "0.9")
  expect_identical(out$name, "Toy model")
  expect_identical(out$version, "two")
  # every parameter with its link, in the specification's order, as a list
  expect_identical(
    out$links,
    list(d = "identity", a = "log", b = "identity", s = "log")
  )
  # the fixed ones alone, with their values
  expect_identical(out$fixed, list(s = 0.5))
  expect_identical(out$alternatives, list(c("a", "b")))
  expect_identical(out$resp_vars, list(response = "y"))
  expect_identical(out$other_vars, list(n_trials = "n", dist = "normal"))
  expect_identical(out$variable_precision, FALSE)
  expect_identical(out$regex, FALSE)
  expect_identical(out$regex_vars, character())
  expect_identical(out$trial_level, FALSE)
  expect_identical(out$prior_column, "nlpar")
  expect_identical(
    out$functions, list(density = "dtoy", generator = "rtoy")
  )
  expect_identical(out$prior_version, NA_character_)
})

test_that("a specification without a version, a group or a parameter", {
  spec <- toy_spec()
  spec$version <- NA_character_
  expect_identical(
    metadata_from_spec(spec, toy_model())$version, NA_character_
  )

  spec <- toy_spec()
  spec$parameters$alternative_group <- NA_character_
  expect_identical(metadata_from_spec(spec, toy_model())$alternatives, list())

  spec <- toy_spec()
  spec$parameters <- spec$parameters[0L, ]
  out <- metadata_from_spec(spec, toy_model())
  expect_identical(out$links, list())
  expect_identical(out$fixed, list())
  expect_identical(out$alternatives, list())

  # no functions named: the element keeps its shape
  spec <- toy_spec()
  spec$functions <- NULL
  expect_identical(
    metadata_from_spec(spec, toy_model())$functions,
    list(density = NA_character_, generator = NA_character_)
  )
})

test_that("alternative groups come in the order they first appear", {
  spec <- toy_spec()
  spec$parameters <- data.frame(
    parameter = c("p", "q", "r", "s", "t"),
    description = "",
    link = "identity",
    fixed = FALSE,
    value = NA_real_,
    alternative_group = c("q|s", "p|r|t", "q|s", "p|r|t", "p|r|t"),
    softmax = FALSE
  )
  expect_identical(
    metadata_from_spec(spec, toy_model())$alternatives,
    list(c("q", "s"), c("p", "r", "t"))
  )
})

test_that("variable precision is tau among a circular model's parameters", {
  with_tau <- toy_spec()
  with_tau$parameters$parameter[[1L]] <- "tau"
  circular <- toy_model(class = c("circular", "mixture2p"))

  expect_true(metadata_from_spec(with_tau, circular)$variable_precision)
  # tau on a model that is not circular is some other parameter
  expect_false(metadata_from_spec(with_tau, toy_model())$variable_precision)
  expect_false(metadata_from_spec(toy_spec(), circular)$variable_precision)
  # and the object's own flag is not what is read
  flagged <- toy_model(
    class = c("circular", "mixture2p"), variable_precision = TRUE
  )
  expect_false(metadata_from_spec(toy_spec(), flagged)$variable_precision)
})

test_that("what the specification lacks is read from the object", {
  spec <- toy_spec()

  regex <- toy_model()
  attr(regex, "regex") <- TRUE
  attr(regex, "regex_vars") <- c("nt_features", "nt_distances")
  out <- metadata_from_spec(spec, regex)
  expect_true(out$regex)
  expect_identical(out$regex_vars, c("nt_features", "nt_distances"))

  trial <- toy_model()
  trial$other_vars$trial_level <- TRUE
  expect_true(metadata_from_spec(spec, trial)$trial_level)

  expect_identical(
    metadata_from_spec(spec, toy_model(dpar_since = "1.5.0"))$prior_column,
    "dpar"
  )

  # a custom m3 declares parameters the specification does not list; they
  # follow the specification's own, and one it does list is not doubled
  custom <- toy_model(class = c("m3", "m3_custom"))
  custom$links <- list(c = "log", s = "identity", a = "logit")
  expect_identical(
    metadata_from_spec(spec, custom)$links,
    list(
      d = "identity", a = "log", b = "identity", s = "log", c = "log"
    )
  )
  # only for that class: any other model's own links are not consulted
  other <- toy_model()
  other$links <- list(c = "log")
  expect_identical(
    names(metadata_from_spec(spec, other)$links), c("d", "a", "b", "s")
  )
})

test_that("a specification that lacks an element is refused by name", {
  model <- toy_model()

  spec <- toy_spec()
  spec$parameters <- NULL
  expect_error(metadata_from_spec(spec, model), "has no parameters")
  expect_error(metadata_from_spec(spec, model), "contract version 0.9")
  expect_error(
    metadata_from_spec(spec, model), "reads contract versions 0.9 and 1.x"
  )

  for (element in c("resp_vars", "other_vars")) {
    spec <- toy_spec()
    spec[[element]] <- NULL
    expect_error(
      metadata_from_spec(spec, model), paste("has no", element)
    )
  }

  columns <- c("parameter", "link", "fixed", "value", "alternative_group")
  for (column in columns) {
    spec <- toy_spec()
    spec$parameters[[column]] <- NULL
    expect_error(
      metadata_from_spec(spec, model),
      paste0("has no parameters\\$", column, "\\b")
    )
  }

  spec <- toy_spec()
  spec$contract_version <- NULL
  expect_error(metadata_from_spec(spec, model), "has no contract_version")
  spec$contract_version <- "soon"
  expect_error(
    metadata_from_spec(spec, model), "has no readable contract_version"
  )
  expect_error(metadata_from_spec(NULL, model), "has no contract_version")
})

test_that("an unknown major contract version warns once a session", {
  id <- "bmmtools_model_contract_version"
  rlang::reset_warning_verbosity(id)
  withr::defer(rlang::reset_warning_verbosity(id))
  model <- toy_model()

  for (known in c("0.9", "1.0", "1.7")) {
    spec <- toy_spec()
    spec$contract_version <- known
    expect_no_warning(metadata_from_spec(spec, model))
  }

  spec <- toy_spec()
  spec$contract_version <- "2.0"
  warned <- expect_warning(
    out <- metadata_from_spec(spec, model), "contract is version 2.0"
  )
  expect_match(
    gsub("\\s+", " ", conditionMessage(warned)),
    "version 2.0; this bmmtools was written for 0.9 and 1.x.",
    fixed = TRUE
  )
  # it is still read
  expect_identical(out$contract_version, "2.0")
  expect_identical(out$fixed, list(s = 0.5))
  # and the second time in silence
  expect_no_warning(metadata_from_spec(spec, model))
})

# metadata_from_fields() -----------------------------------------------------

test_that("a bmm 1.4 circular model is read from its fields", {
  model <- stub_bmmodel(
    parameters = c("mu1", "kappa", "thetat", "mu2", "kappa2"),
    links = list(mu1 = "tan_half", kappa = "log", thetat = "logit"),
    fixed = list(mu1 = 0, mu2 = 0, kappa2 = -100),
    resp_vars = list(resp_error = "y"),
    class = c("circular", "mixture2p"),
    version = "NA"
  )
  out <- metadata_from_fields(model)

  expect_named(out, metadata_names())
  expect_identical(out$backend, "fields")
  expect_identical(out$contract_version, NA_character_)
  expect_identical(out$name, "toy")
  # bmm 1.4 writes the string "NA" for a model without versions
  expect_identical(out$version, NA_character_)
  expect_identical(
    out$links, list(mu1 = "tan_half", kappa = "log", thetat = "logit")
  )
  expect_identical(out$fixed, list(mu1 = 0, mu2 = 0, kappa2 = -100))
  expect_identical(out$alternatives, list())
  expect_identical(out$resp_vars, list(resp_error = "y"))
  expect_identical(out$other_vars, list())
  expect_false(out$variable_precision)
  expect_false(out$regex)
  expect_identical(out$regex_vars, character())
  expect_false(out$trial_level)
  expect_identical(out$prior_column, "nlpar")
  expect_identical(
    out$functions,
    list(density = NA_character_, generator = NA_character_)
  )
  expect_identical(out$prior_version, NA_character_)
})

test_that("the fields that are there only sometimes are read when there", {
  version_of <- function(version) {
    metadata_from_fields(list(version = version))$version
  }
  expect_identical(version_of(NULL), NA_character_)
  expect_identical(version_of(NA), NA_character_)
  expect_identical(version_of(""), NA_character_)
  expect_identical(version_of("NA"), NA_character_)
  expect_identical(version_of("slot"), "slot")

  model <- stub_bmmodel(
    parameters = c("d", "criterion", "bias"),
    links = list(d = "identity", criterion = "identity", bias = "identity"),
    other_vars = list(stimulus = "stim", trial_level = TRUE),
    alternatives = list(c("criterion", "bias")),
    dpar_since = "1.5.0", variable_precision = TRUE
  )
  attr(model, "regex") <- TRUE
  attr(model, "regex_vars") <- "nt_features"
  out <- metadata_from_fields(model)
  expect_identical(out$alternatives, list(c("criterion", "bias")))
  expect_true(out$variable_precision)
  expect_true(out$regex)
  expect_identical(out$regex_vars, "nt_features")
  expect_true(out$trial_level)
  expect_identical(out$prior_column, "dpar")

  # any list will do, and nothing is an error
  bare <- metadata_from_fields(list())
  expect_named(bare, metadata_names())
  expect_identical(bare$name, NA_character_)
  expect_identical(bare$links, list())
  expect_identical(bare$fixed, list())
  expect_identical(bare$resp_vars, list())
})

# model_parameters() on the fields -------------------------------------------
#
# What model_parameters() returned before it read through this file, for
# three shapes of model. The lists are written out from its rule: the
# candidates are the linked parameters that are not fixed, one member of
# each alternative group is free, and the links and fixed values are
# handed on as the model has them.

test_that("model_parameters() on the fields is what it always was", {
  local_mocked_bindings(model_backend = function() "fields")
  local_clean_store()

  circular <- stub_bmmodel(
    parameters = c("mu1", "kappa", "thetat", "mu2", "kappa2"),
    links = list(mu1 = "tan_half", kappa = "log", thetat = "logit"),
    fixed = list(mu1 = 0, mu2 = 0, kappa2 = -100),
    class = c("circular", "mixture2p")
  )
  expect_identical(
    model_parameters(circular),
    list(
      free = c("kappa", "thetat"),
      fixed = c("mu1", "mu2", "kappa2"),
      links = list(mu1 = "tan_half", kappa = "log", thetat = "logit"),
      fixed_values = list(mu1 = 0, mu2 = 0, kappa2 = -100),
      alternatives = list(),
      unchosen = character(),
      candidates = c("kappa", "thetat")
    )
  )

  sdt_links <- list(
    d = "identity", criterion = "identity", bias = "identity",
    sdratio = "log"
  )
  sdt <- stub_bmmodel(
    parameters = names(sdt_links),
    links = sdt_links,
    fixed = list(sdratio = 0),
    alternatives = list(c("criterion", "bias")),
    class = c("sdt", "sdt_yn")
  )
  expect_identical(
    model_parameters(sdt, named = "bias"),
    list(
      free = c("d", "bias"),
      fixed = "sdratio",
      links = sdt_links,
      fixed_values = list(sdratio = 0),
      alternatives = list(c("criterion", "bias")),
      unchosen = "criterion",
      candidates = c("d", "criterion", "bias")
    )
  )
  # nothing named: bmm's default, the group's first
  expect_identical(model_parameters(sdt)$free, c("d", "criterion"))
  expect_identical(model_parameters(sdt)$unchosen, "bias")

  # a fixed parameter the model gives no link, as the response-time
  # models keep their `mu`
  rt <- stub_bmmodel(
    parameters = c("drift", "bound", "s"),
    links = list(drift = "identity", bound = "log", s = "log"),
    fixed = list(s = 0, mu = 0),
    class = "ezdm"
  )
  expect_identical(
    model_parameters(rt),
    list(
      free = c("drift", "bound"),
      fixed = c("s", "mu"),
      links = list(drift = "identity", bound = "log", s = "log"),
      fixed_values = list(s = 0, mu = 0),
      alternatives = list(),
      unchosen = character(),
      candidates = c("drift", "bound")
    )
  )
})

# model_metadata(): the model is not touched, the result is kept -------------

test_that("reading a model leaves the object as it was", {
  skip_if_not_installed("bmm")
  local_clean_store()
  model <- bmm::mixture2p(resp_error = "y")
  before <- rlang::hash(model)
  attributes_before <- names(attributes(model))

  for (backend in unique(c("fields", model_backend()))) {
    local_mocked_bindings(model_backend = function() backend)
    out <- model_metadata(model)
    expect_identical(out$backend, backend)
    expect_identical(rlang::hash(model), before)
    expect_identical(names(attributes(model)), attributes_before)
    # nor does the result carry the model or anything hashed with it
    expect_named(out, metadata_names())
  }
})

test_that("a model is read once and then remembered", {
  local_clean_store()
  n_read <- 0L
  local_mocked_bindings(
    model_backend = function() "spec",
    bmm_model_spec = function(model) {
      n_read <<- n_read + 1L
      spec <- toy_spec()
      # the link the object states, so that two models differ in the result
      spec$parameters$link[[2L]] <- model$links$a
      spec
    }
  )
  model <- toy_model()

  first <- model_metadata(model)
  expect_identical(n_read, 1L)
  expect_identical(first$links$a, "log")
  second <- model_metadata(model)
  expect_identical(n_read, 1L)
  expect_identical(second, first)
  # an equal model built anew is the same model
  expect_identical(model_metadata(toy_model()), first)
  expect_identical(n_read, 1L)

  # a model that differs in one link is another model
  changed <- model
  changed$links$a <- "logit"
  expect_identical(model_metadata(changed)$links$a, "logit")
  expect_identical(n_read, 2L)
  expect_identical(model_metadata(model)$links$a, "log")
  expect_identical(n_read, 2L)
  expect_length(metadata_store, 2L)

  # the two backends do not share an entry
  local_mocked_bindings(model_backend = function() "fields")
  expect_identical(model_metadata(model)$backend, "fields")
  expect_identical(n_read, 2L)
  expect_length(metadata_store, 3L)

  reset_model_metadata()
  expect_length(metadata_store, 0L)
  local_mocked_bindings(model_backend = function() "spec")
  model_metadata(model)
  expect_identical(n_read, 3L)
})

test_that("the store is emptied when it is full", {
  local_clean_store()
  # the size the package ships with
  expect_identical(metadata_store_size(), 100L)
  local_mocked_bindings(
    model_backend = function() "fields",
    metadata_store_size = function() 3L
  )
  for (i in 1:3) model_metadata(list(name = paste("model", i)))
  expect_length(metadata_store, 3L)
  # the fourth model finds the store full, which empties it first
  out <- model_metadata(list(name = "model 4"))
  expect_length(metadata_store, 1L)
  expect_identical(out$name, "model 4")
  # a model read before is read again, with the same result
  expect_identical(model_metadata(list(name = "model 1"))$name, "model 1")
  expect_length(metadata_store, 2L)
})

# a model bmm cannot describe ------------------------------------------------

test_that("an error of bmm's model_spec() is not answered from the fields", {
  local_clean_store()
  local_mocked_bindings(
    model_backend = function() "spec",
    bmm_model_spec = function(model) stop("bmm says no")
  )
  model <- toy_model(class = c("circular", "mixture2p"))
  err <- expect_error(
    model_metadata(model),
    "Can't read this model through bmm's `model_spec()`",
    fixed = TRUE
  )
  # bmm's own error is under ours, and the bullet names the model
  expect_identical(conditionMessage(err$parent), "bmm says no")
  message <- gsub("\\s+", " ", conditionMessage(err))
  expect_match(message, "bmmodel/circular/mixture2p", fixed = TRUE)
  expect_match(
    message, "Build the model with its bmm constructor.",
    fixed = TRUE
  )
  # nothing was kept, so the next read asks bmm again
  expect_length(metadata_store, 0L)
  expect_error(model_links(model), "Can't read this model")
})

test_that("bmm's model_spec() refuses a model without bmm's fields", {
  skip_if_no_model_spec()
  local_clean_store()
  bare <- structure(
    list(name = "toy", links = list(a = "log")),
    class = "bmmodel"
  )
  err <- expect_error(model_metadata(bare), "Can't read this model")
  expect_s3_class(err$parent, "error")
  expect_true(nzchar(conditionMessage(err$parent)))
})

# the readers ----------------------------------------------------------------

test_that("the readers return what the fields they replace held", {
  local_mocked_bindings(model_backend = function() "fields")
  local_clean_store()
  model <- stub_bmmodel(
    parameters = c("mu", "kappa", "tau"),
    links = list(mu = "tan_half", kappa = "log", tau = "log"),
    fixed = list(mu = 0),
    resp_vars = list(resp_error = "y", resp_cats = c("c1", "c2")),
    other_vars = list(
      set_size = 3, nt_features = c("nt1", "nt2"), trial_level = TRUE
    ),
    class = c("circular", "mixture3p", "mixture3p_slot"),
    version = "slot", name = "A model",
    variable_precision = TRUE, dpar_since = "1.5.0"
  )
  attr(model, "regex_vars") <- "nt_features"

  expect_identical(
    model_links(model), list(mu = "tan_half", kappa = "log", tau = "log")
  )
  expect_identical(
    model_resp_vars(model),
    list(resp_error = "y", resp_cats = c("c1", "c2"))
  )
  expect_identical(
    model_other_vars(model),
    list(set_size = 3, nt_features = c("nt1", "nt2"), trial_level = TRUE)
  )
  expect_identical(model_response_columns(model), c("y", "c1", "c2"))
  # the character entries: a number or a flag names no column
  expect_identical(
    model_columns(model),
    list(
      resp_error = "y", resp_cats = c("c1", "c2"),
      nt_features = c("nt1", "nt2")
    )
  )
  expect_identical(model_version(model), "slot")
  expect_identical(model_display_name(model), "A model")
  expect_true(model_is_vp(model))
  expect_true(model_is_trial_level(model))
  # regex_vars says which arguments may be patterns; they are ones only
  # when the model was built with regex = TRUE
  expect_identical(model_regex_vars(model), character())
  attr(model, "regex") <- TRUE
  expect_identical(model_regex_vars(model), "nt_features")
})

test_that("a model without a name is shown by its class", {
  local_mocked_bindings(model_backend = function() "fields")
  local_clean_store()
  expect_identical(
    model_display_name(structure(list(), class = c("bmmodel", "mpt"))), "mpt"
  )
  expect_identical(
    model_display_name(structure(list(), class = "bmmodel")), "unknown"
  )
  plain <- stub_bmmodel("a", list(a = "log"))
  expect_identical(model_version(plain), NA_character_)
  expect_false(model_is_vp(plain))
  expect_false(model_is_trial_level(plain))
  expect_identical(model_response_columns(plain), NULL)
})

test_that("a fit's link table is that of the model it carries", {
  local_clean_store()
  # the saved fit is of bmm 1.4's mixture2p, whose location is `mu1`
  fit <- mixture2p_fit()
  expect_identical(
    model_links_of(fit),
    c(mu1 = "tan_half", kappa = "log", thetat = "logit")
  )
  # the table is read from the model in the fit, not from a record of it
  changed <- fit
  changed$bmm$model$links$kappa <- "identity"
  expect_identical(
    model_links_of(changed),
    c(mu1 = "tan_half", kappa = "identity", thetat = "logit")
  )
  # a fit that carries no model has no table
  bare <- fit
  bare$bmm <- NULL
  expect_null(model_links_of(bare))
})

# the stub -------------------------------------------------------------------

test_that("the stub carries the fields of a real model and no other", {
  stub <- stub_bmmodel(
    parameters = c("kappa", "thetat"),
    links = list(kappa = "log", thetat = "logit")
  )
  expect_named(stub, stub_fields())
  expect_s3_class(stub, "bmmodel", exact = TRUE)
  expect_identical(stub$version, "NA")
  expect_identical(names(stub$parameters), c("kappa", "thetat"))

  # only what is asked for is added
  more <- stub_bmmodel(
    "a", list(a = "log"),
    alternatives = list(c("a", "b")), dpar_since = "1.5.0",
    class = c("circular", "mixture2p")
  )
  expect_named(
    more, c(stub_fields(), "alternative_parameters", "dpar_since")
  )
  expect_identical(class(more), c("bmmodel", "circular", "mixture2p"))

  # a real model has every one of them
  skip_if_not_installed("bmm")
  for (real in list(
    bmm::mixture2p(resp_error = "y"),
    bmm::sdt_yn(response = "y", stimulus = "stim", n_trials = "n"),
    bmm::ezdm(
      mean_rt = "mrt", var_rt = "vrt", n_upper = "nu", n_trials = "n",
      version = "3par"
    )
  )) {
    expect_true(all(stub_fields() %in% names(real)))
  }
})

test_that("bmm's model_spec() reads the stub as it reads a real model", {
  skip_if_no_model_spec()
  local_clean_store()
  stub <- stub_bmmodel(
    parameters = c("mu1", "kappa", "thetat"),
    links = list(mu1 = "tan_half", kappa = "log", thetat = "logit"),
    fixed = list(mu1 = 0),
    resp_vars = list(resp_error = "y"),
    class = c("circular", "mixture2p")
  )
  spec <- bmm::model_spec(stub)
  expect_identical(spec$parameters$parameter, c("mu1", "kappa", "thetat"))
  expect_identical(spec$parameters$link, c("tan_half", "log", "logit"))
  expect_identical(spec$parameters$fixed, c(TRUE, FALSE, FALSE))
  expect_identical(spec$version, NA_character_)

  out <- model_metadata(stub)
  expect_identical(out$backend, "spec")
  expect_identical(
    out$links, list(mu1 = "tan_half", kappa = "log", thetat = "logit")
  )
  expect_identical(out$fixed, list(mu1 = 0))
  expect_identical(out$resp_vars, list(resp_error = "y"))
  expect_identical(out$version, NA_character_)

  # a stub of no bmm class is read as well
  plain <- stub_bmmodel("a", list(a = "log"), alternatives = list(c("a", "b")))
  expect_identical(model_metadata(plain)$links, list(a = "log"))
})

# the two backends on bmm's own models ---------------------------------------

# Where the two ways of reading the same object differ, and nowhere else:
# the specification lists m3's fixed `b` with a link, the object does
# not; the object keeps a fixed `mu` for the response-time models that
# bmm does not declare a parameter; the object's `other_vars` of an mpt
# holds an internal `link` that is no argument of the constructor.
backend_differences <- function() {
  list(
    links_only_in_spec = list(m3_ss = "b", m3_cs = "b", m3_custom = "b"),
    fixed_only_in_fields = list(
      cswald_simple = "mu", cswald_crisk = "mu", ddm = "mu",
      ezdm_3par = "mu", ezdm_4par = "mu"
    ),
    columns_only_in_fields = list(mpt = "link", mpt_trial = "link")
  )
}

test_that("the two backends agree on every bmm model", {
  skip_if_no_model_spec()
  local_clean_store()
  models <- built_cases()
  expect_length(models, 46L)
  differences <- backend_differences()
  or_none <- function(x) x %||% character()
  # the names of `a` that `b` lacks; a list without names has none
  only_in <- function(a, b) as.character(setdiff(names(a), names(b)))

  for (case in names(models)) {
    model <- models[[case]]
    fields <- metadata_from_fields(model)
    spec <- model_metadata(model)
    expect_identical(spec$backend, "spec", info = case)

    # the parameters that are estimated, and their links
    free_fields <- setdiff(names(fields$links), names(fields$fixed))
    free_spec <- setdiff(names(spec$links), names(spec$fixed))
    expect_identical(free_spec, free_fields, info = case)
    expect_identical(
      spec$links[free_spec], fields$links[free_fields],
      info = case
    )
    # every link both name, in the same order
    shared <- intersect(names(fields$links), names(spec$links))
    expect_identical(
      intersect(names(spec$links), names(fields$links)), shared,
      info = case
    )
    expect_identical(spec$links[shared], fields$links[shared], info = case)
    expect_identical(
      only_in(spec$links, fields$links),
      or_none(differences$links_only_in_spec[[case]]),
      info = case
    )
    expect_identical(
      only_in(fields$links, spec$links), character(),
      info = case
    )

    # the fixed parameters and their values
    expect_identical(
      only_in(fields$fixed, spec$fixed),
      or_none(differences$fixed_only_in_fields[[case]]),
      info = case
    )
    expect_identical(
      only_in(spec$fixed, fields$fixed), character(),
      info = case
    )
    shared <- intersect(names(fields$fixed), names(spec$fixed))
    expect_identical(spec$fixed[shared], fields$fixed[shared], info = case)

    expect_identical(
      spec$alternatives, unname(fields$alternatives),
      info = case
    )
    expect_identical(spec$resp_vars, fields$resp_vars, info = case)
    expect_identical(spec$version, fields$version, info = case)
    expect_identical(spec$name, fields$name, info = case)
    expect_identical(
      spec$variable_precision, fields$variable_precision,
      info = case
    )

    # what the package makes of them is the same either way: the free
    # set, the groups, the members not chosen and what a value may name
    made_spec <- model_parameters(model)
    made_fields <- with_mocked_bindings(
      model_parameters(model),
      model_backend = function() "fields"
    )
    for (piece in c("free", "alternatives", "unchosen", "candidates")) {
      expect_identical(
        made_spec[[piece]], made_fields[[piece]],
        info = paste(case, piece)
      )
    }
    expect_identical(
      made_spec$links[made_spec$free], made_fields$links[made_fields$free],
      info = case
    )

    # what the model names as columns
    columns_fields <- Filter(
      is.character, c(fields$resp_vars, fields$other_vars)
    )
    columns_spec <- Filter(is.character, c(spec$resp_vars, spec$other_vars))
    expect_identical(
      only_in(columns_fields, columns_spec),
      or_none(differences$columns_only_in_fields[[case]]),
      info = case
    )
    expect_identical(
      only_in(columns_spec, columns_fields), character(),
      info = case
    )
    for (column in names(columns_spec)) {
      expect_identical(
        columns_spec[[column]], columns_fields[[column]],
        info = paste(case, column)
      )
    }
    # and every other plain entry of the specification's other_vars, a
    # number or a flag, is the object's (an mpt's trees are objects,
    # which the specification writes out as text)
    for (key in names(spec$other_vars)) {
      theirs <- fields$other_vars[[key]]
      if (is.atomic(theirs)) {
        expect_identical(
          spec$other_vars[[key]], theirs,
          info = paste(case, key)
        )
      }
    }
  }
  # each listed difference belongs to a model that was compared
  expect_true(all(unlist(lapply(differences, names)) %in% names(models)))
})

test_that("every link of a bmm model is one bmmtools knows", {
  skip_if_no_model_spec()
  known <- c(link_vocabulary(), joint_links())
  models <- built_cases()
  for (case in names(models)) {
    links <- bmm::model_spec(models[[case]])$parameters$link
    expect_true(all(links %in% known), info = case)
  }
})

test_that("the reads from the object hold on bmm's own models", {
  skip_if_no_model_spec()
  local_clean_store()
  models <- built_cases()

  # a pattern is told from a column name
  expect_identical(model_regex_vars(models$mixture3p_regex), "nt_features")
  expect_identical(
    model_regex_vars(models$imm_full_regex),
    c("nt_features", "nt_distances")
  )
  expect_identical(model_regex_vars(models$mixture3p_col), character())
  # two models that differ in `regex` alone have one specification
  plain <- bmm::mixture3p(resp_error = "y", nt_features = "nt", set_size = "ss")
  expect_identical(
    bmm::model_spec(plain), bmm::model_spec(models$mixture3p_regex)
  )
  expect_identical(model_regex_vars(plain), character())

  # a custom m3 has the parameters its `links =` declares
  custom <- model_metadata(models$m3_custom)
  expect_identical(
    setdiff(names(custom$links), names(custom$fixed)), c("c", "a")
  )
  expect_identical(custom$links[c("c", "a")], list(c = "log", a = "log"))
  # which the specification alone does not give
  expect_identical(
    bmm::model_spec(models$m3_custom)$parameters$parameter, "b"
  )

  expect_true(model_is_trial_level(models$sdt_yn_trial))
  expect_false(model_is_trial_level(models$sdt_yn))

  expect_identical(model_metadata(models$mixture2p)$prior_column, "dpar")
  expect_identical(model_metadata(models$imm_abc)$prior_column, "dpar")
  expect_identical(model_metadata(models$sdt_yn)$prior_column, "nlpar")
  expect_identical(model_metadata(models$sdm)$prior_column, "nlpar")

  # variable precision, by bmm's rule and by the object's flag
  for (case in names(models)) {
    expect_identical(
      model_is_vp(models[[case]]),
      isTRUE(models[[case]]$variable_precision),
      info = case
    )
  }
  expect_true(model_is_vp(models$mixture2p_simple_vp))
  expect_false(model_is_vp(models$mixture2p_simple))
})

# keys and hashes ------------------------------------------------------------

test_that("a plan's hash and the fit key do not depend on the backend", {
  skip_if_no_model_spec()
  local_clean_store()
  m3 <- bmm::m3(
    resp_cats = c("corr", "other", "npl"), num_options = c(1, 4, 5),
    choice_rule = "simple", version = "ss"
  )
  plans <- function() {
    list(
      mixture2p = validation_plan("mixture2p", seed = 1),
      ezdm = validation_plan("ezdm", seed = 1),
      m3 = validation_plan(m3, pars = c(c = 2, a = 0.5), seed = 1)
    )
  }
  model_key <- function(model) {
    cache_key(NULL, data.frame(), model, NULL, list())$components[["model"]]
  }

  expect_identical(model_backend(), "spec")
  by_spec <- plans()
  keys_spec <- lapply(by_spec, function(plan) model_key(plan$model))

  local_mocked_bindings(model_backend = function() "fields")
  by_fields <- plans()
  keys_fields <- lapply(by_fields, function(plan) model_key(plan$model))

  for (name in names(by_spec)) {
    expect_identical(by_spec[[name]]$hash, by_fields[[name]]$hash, info = name)
    expect_identical(
      plan_hash_input(by_spec[[name]]), plan_hash_input(by_fields[[name]]),
      info = name
    )
    expect_identical(keys_spec[[name]], keys_fields[[name]], info = name)
    # the fit key's model component is the hash of the object alone
    expect_identical(
      keys_spec[[name]], rlang::hash(by_spec[[name]]$model),
      info = name
    )
  }
})

# no read outside this file --------------------------------------------------
#
# Every function of the package is walked for a read of a model's field:
# `model$<field>` or `model[["<field>"]]` on an expression that ends in
# `model` (`x$model`, `fit$bmm$model`) or is a call of `model_for()`, and
# `attr(model, ...)`. Reads of the class are not looked at: a model is
# still told by its class. A function may read a field only when it is
# listed below, and a function listed below must still read one, so the
# list can only shrink.

model_fields <- function() {
  c(
    "links", "fixed_parameters", "alternative_parameters", "parameters",
    "default_priors", "resp_vars", "other_vars", "version", "name",
    "variable_precision", "dpar_since"
  )
}

direct_model_reads <- function(fn) {
  found <- character()
  walk <- function(e) {
    if (is.call(e) && is.symbol(e[[1L]])) {
      op <- as.character(e[[1L]])
      if (op %in% c("$", "[[") && length(e) == 3L) {
        field <- e[[3L]]
        field <- if (is.symbol(field) || is.character(field)) {
          as.character(field)
        } else {
          NA_character_
        }
        lhs <- paste(deparse(e[[2L]], width.cutoff = 500L), collapse = "")
        is_model <- grepl("(^|\\$|@)model$|^model_for\\(", lhs)
        if (field %in% model_fields() && is_model) {
          found <<- c(found, paste0(lhs, "$", field))
        }
      }
      is_attr <- identical(op, "attr") && length(e) >= 2L &&
        identical(e[[2L]], quote(model))
      if (is_attr) {
        found <<- c(found, paste(deparse(e), collapse = ""))
      }
    }
    if (is.call(e) || is.pairlist(e)) {
      parts <- as.list(e)
      for (i in seq_along(parts)) {
        # an argument without a default is the empty symbol
        if (identical(parts[[i]], quote(expr = ))) next
        walk(parts[[i]])
      }
    }
    invisible(NULL)
  }
  walk(body(fn))
  walk(formals(fn))
  found
}

# the package's own functions; under load_all() the test helpers can sit
# in the namespace too and are left out by their source file
package_functions <- function() {
  ns <- asNamespace("bmmtools")
  fns <- Filter(is.function, mget(ls(ns, all.names = TRUE), envir = ns))
  from_tests <- vapply(fns, function(fn) {
    file <- utils::getSrcFilename(fn, full.names = TRUE)
    length(file) == 1L && grepl("tests/testthat", file, fixed = TRUE)
  }, logical(1))
  fns[!from_tests]
}

# the functions that may still read a field of a model
allowed_model_readers <- function() {
  c(
    # the two backends, which is where the reads belong
    "metadata_from_fields", "metadata_from_spec",
    # a grid's record of its models' link tables, and its response columns
    "recovery_grid",
    # the columns a model names, in the adapters
    "trial_design_columns", "count_design_columns", "count_total_columns",
    "check_ranking_design", "generate_sdt_yn", "generate_sdt_mafc",
    "generate_sdt_ranking", "generate_ezdm", "ezdm_4par_columns",
    "generate_ezdm_4par", "generate_ddm", "generate_cswald",
    "generate_mixture2p", "generate_sdm", "generate_mixture3p",
    "generate_imm", "sdm_options", "nontarget_trials", "m3_activations",
    "m3_options", "m3_counts", "generate_m3",
    # in the densities
    "check_density_data", "density_sdt_yn", "density_sdt_mafc",
    "density_sdt_ranking", "density_ezdm", "density_ezdm_4par",
    "density_ddm", "density_cswald", "density_mixture2p", "density_sdm",
    # and in the engine, the checks, the calibration and the printing
    "check_generated", "check_tasks", "check_trial_design_columns",
    "check_covariates", "prior_observed", "sbc_parameter_formulas",
    "check_generated_data", "print.bmmtools_simulation",
    "format.bmmtools_prior_check",
    # the prior check
    "yrep_list", "response_range", "ranking_rows",
    # and its summaries of trial-row data
    "is_trial_row", "stimulus_rows", "pairs_sdt_ranking", "pairs_sdt_cdp",
    "trial_row_summary"
  )
}

test_that("the walk finds a read of a model's field, and only that", {
  reads <- function(fn) direct_model_reads(fn)
  expect_identical(reads(function(model) model$links), "model$links")
  expect_identical(
    reads(function(x) x$model[["resp_vars"]]$resp_error),
    "x$model$resp_vars"
  )
  expect_identical(
    reads(function(fit) unlist(fit$bmm$model$links)), "fit$bmm$model$links"
  )
  expect_identical(
    reads(function(i) model_for(i)$other_vars$m), "model_for(i)$other_vars"
  )
  expect_identical(
    reads(function(model) {
      model$other_vars$num_options <- 3
      model
    }),
    "model$other_vars"
  )
  expect_identical(
    reads(function(model) isTRUE(attr(model, "regex"))),
    "attr(model, \"regex\")"
  )
  # inside a function defined in the body, and in a default argument
  expect_identical(
    reads(function(models) lapply(models, function(model) model$version)),
    "model$version"
  )
  expect_identical(
    reads(function(model, v = model$version) v), "model$version"
  )
  # not a model's field, not a model, or a class read
  expect_identical(reads(function(model) model$requirements), character())
  expect_identical(reads(function(plan) plan$version), character())
  expect_identical(reads(function(spec) spec$name), character())
  expect_identical(reads(function(model) class(model)), character())
  expect_identical(
    reads(function(model) model_links(model)$kappa), character()
  )
})

test_that("no function reads a model's field outside the reader", {
  fns <- package_functions()
  # the walk sees the package: far more functions than it allows to read
  expect_gt(length(fns), 500L)
  reads <- lapply(fns, direct_model_reads)
  readers <- names(reads)[lengths(reads) > 0L]
  allowed <- allowed_model_readers()

  not_allowed <- setdiff(readers, allowed)
  expect_identical(
    not_allowed, character(),
    info = paste(
      "these read a field of a model directly; use the readers of",
      "R/model-metadata.R:",
      paste(not_allowed, collapse = ", ")
    )
  )
  # a listed function that reads nothing any more comes off the list
  expect_identical(setdiff(allowed, readers), character())
  expect_identical(anyDuplicated(allowed), 0L)
})
