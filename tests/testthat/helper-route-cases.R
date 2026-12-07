# The route's keys with a real bmm model each: the versions no adapter
# simulates, their `+variable_precision` forms, and the layouts the coverage
# walk cannot see. Real constructors, so that a test sees the parameter
# names and the design columns of the installed bmm and not those of a
# stand-in.
#
# A case holds `constructor`, the bmm function it needs; `build`, which makes
# the model; `pars`, link scale under bmm's names; and `design`, the rows of
# one subject, or `NULL` with `n` rows for a model that reads no column.

route_cases <- function() {
  nt <- c("nt1", "nt2")
  stimulus <- data.frame(stimulus = rep(0:1, 15))
  counts <- data.frame(stimulus = 0:1, n_trials = 60)
  lures <- data.frame(
    ss = rep_len(1:3, 30),
    nt1 = rep_len(c(1.2, -2.4, 0.6, 2.9, -0.8), 30),
    nt2 = rep_len(c(-1.5, 2.1, -0.3, 1), 30),
    dist1 = rep_len(c(1, 2, 0.5), 30),
    dist2 = rep_len(c(2, 0.5, 1.5, 3), 30)
  )
  lures[lures$ss < 2, c("nt1", "dist1")] <- NA
  lures[lures$ss < 3, c("nt2", "dist2")] <- NA
  slot_sizes <- data.frame(ss = rep(c(2, 4), each = 15))
  trees <- function() {
    list(
      bmm::mpt_tree("target", old ~ D + (1 - D) * g, new ~ (1 - D) * (1 - g)),
      bmm::mpt_tree("lure", old ~ (1 - D) * g, new ~ D + (1 - D) * (1 - g))
    )
  }
  mpt_pars <- c(D = stats::qlogis(0.7), g = stats::qlogis(0.3))
  cdp_pars <- c(dfam = 1, drec = 0.8, criterion = 0, spacing = 0.1, rcrit = 0.2)
  case <- function(constructor, build, pars, design = NULL, n = 30L) {
    list(
      constructor = constructor, build = build, pars = pars, design = design,
      n = if (is.null(design)) n else nrow(design)
    )
  }
  cases <- list(
    mpt = case(
      "mpt", function() bmm::mpt(trees(), tree_id = "item_type"), mpt_pars,
      data.frame(item_type = c("target", "lure"), n_trials = 50)
    ),
    "mpt+trial_rows" = case(
      "mpt",
      function() bmm::mpt(trees(), tree_id = "item_type", response = "resp"),
      mpt_pars, data.frame(item_type = rep(c("target", "lure"), 15))
    ),
    sdt_cdp = case(
      "sdt_cdp", function() bmm::sdt_cdp("", "stimulus", n_new = 2, n_old = 2),
      cdp_pars, counts
    ),
    "sdt_cdp+trial_rows" = case(
      "sdt_cdp", function() {
        bmm::sdt_cdp(
          stimulus = "stimulus", n_new = 2, n_old = 2, judgment = "judgment",
          confidence = "confidence"
        )
      }, cdp_pars, stimulus
    ),
    sdt_rating_standard = case(
      "sdt_rating", function() bmm::sdt_rating(paste0("r", 1:5), "stimulus"),
      c(d = 1.7, criterion = 0.9, spacing = 0.3), counts
    ),
    "sdt_rating_standard+trial_rows" = case(
      "sdt_rating", function() {
        bmm::sdt_rating("rating", "stimulus", n_ratings = 6)
      }, c(d = 1.7, criterion = 0.9, spacing = 0.3), stimulus
    ),
    sdt_rating_dpsdt = case(
      "sdt_rating", function() {
        bmm::sdt_rating("rating", "stimulus", n_ratings = 6, version = "dpsdt")
      }, c(d = 1, criterion = 0.3, spacing = 0, Ro = -0.5), stimulus
    ),
    sdt_rating_metad = case(
      "sdt_rating", function() {
        bmm::sdt_rating("rating", "stimulus", n_ratings = 4, version = "metad")
      }, c(d = 1, criterion = 0.3, spacing = 0, logmratio = -0.2), stimulus
    ),
    psychometric_function = case(
      "psychometric_function", function() {
        bmm::psychometric_function(response = "y", intensity = "intensity")
      },
      c(
        midpoint = 0.3, width = log(0.25), guess = stats::qlogis(0.15),
        lapse = stats::qlogis(0.10)
      ),
      data.frame(intensity = rep(c(0, 0.2, 0.3, 0.4, 1), 6))
    ),
    "psychometric_function+counts" = case(
      "psychometric_function", function() {
        bmm::psychometric_function(
          "k", "intensity",
          n_trials = "n", guess = 0.5, lapse = 0
        )
      },
      c(midpoint = 0.3, width = log(0.25)),
      data.frame(intensity = c(0, 0.2, 0.3, 0.4, 1), n = 20)
    ),
    "sdt_yn+trial_rows" = case(
      "sdt_yn", function() bmm::sdt_yn("resp", "stimulus"),
      c(d = 1.2, criterion = 0.4), stimulus
    ),
    "sdt_mafc+trial_rows" = case(
      "sdt_mafc", function() bmm::sdt_mafc("correct", m = 4), c(d = 1)
    ),
    "sdt_ranking+trial_rows" = case(
      "sdt_ranking", function() bmm::sdt_ranking("rank", m = 4), c(d = 1)
    )
  )
  # the circular models: a version, and the same with variable precision
  circular <- list(
    mixture2p_slot = list(c(kappa = log(8), K = log(2)), "ss"),
    mixture2p_slot_averaging = list(c(kappa = log(8), K = log(2)), "ss"),
    mixture3p_slot = list(c(kappa = 2, K = 0.5, ptarget = 1), nt),
    mixture3p_slot_averaging = list(c(kappa = 2, K = 0.5, ptarget = 1), nt),
    mixture2p_simple = list(
      c(kappa = log(8), thetat = stats::qlogis(0.75)), NULL
    ),
    mixture3p_simple = list(c(kappa = 2, thetat = 1.5, thetant = 0), nt),
    imm_full = list(c(kappa = 2, a = -0.5, c = 0.5, s = 0.3), nt),
    imm_bsc = list(c(kappa = 2, c = 0.5, s = 0.3), nt),
    imm_abc = list(c(kappa = 2, a = -0.5, c = 0.5), nt)
  )
  circular_case <- function(key, variable_precision) {
    model <- sub("_.*$", "", key)
    version <- sub("^[a-z0-9]+_", "", key)
    pars <- circular[[key]][[1L]]
    columns <- circular[[key]][[2L]]
    distances <- model == "imm" && version %in% c("full", "bsc")
    design <- if (identical(columns, "ss")) {
      slot_sizes
    } else if (!is.null(columns)) {
      lures[c("ss", nt, if (distances) c("dist1", "dist2"))]
    }
    build <- function() {
      args <- list("y")
      if (identical(columns, "ss")) args$set_size <- "ss"
      if (identical(columns, nt)) {
        args$nt_features <- nt
        args$set_size <- "ss"
      }
      if (distances) args$nt_distances <- c("dist1", "dist2")
      if (version != "simple") args$version <- version
      if (variable_precision) args$variable_precision <- TRUE
      # a call by name: bmm's argument check reads the call it was made by
      eval(rlang::call2(model, !!!args, .ns = "bmm"))
    }
    case(
      model, build,
      if (variable_precision) c(pars, tau = 0) else pars, design
    )
  }
  for (key in names(circular)) {
    # the simple and the imm versions have adapters; only their
    # variable-precision form is a route key
    has_adapter <- key %in% c("mixture2p_simple", "mixture3p_simple") ||
      startsWith(key, "imm")
    if (!has_adapter) {
      cases[[key]] <- circular_case(key, FALSE)
    }
    cases[[paste0(key, "+variable_precision")]] <- circular_case(key, TRUE)
  }
  cases
}

# One case's model and its design as `simulate_recovery()` takes them, built
# where the installed bmm has the constructor and skipped where it does not.
route_case_model <- function(case) {
  skip_if_no_bmm_model(case$constructor)
  case$build()
}
