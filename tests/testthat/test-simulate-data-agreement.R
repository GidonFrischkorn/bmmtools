# The built-in adapters and bmm's simulate_data() draw the same data from the
# same values under one seed. The comparison is exact (no tolerance) on the
# values, over one subject and no between-subject spread, so that the engine
# draws nothing before the generator. How the draws are ordered differs for
# some adapters: where the adapter draws row by row (ezdm) or trial by trial
# (mixture3p, imm), bmm draws a group of rows in one call, so those models
# are compared one row, or one trial, per call. A column's storage type is
# checked apart, because a type that differs changes a fit's cache key.

# The count models draw 1e5 trials: at 50, an offset of 0.01 in a mapped value
# changes the counts under a given seed only about one time in seven.
count_trials <- 1e5

agreement_whole <- function() {
  ids <- data.frame(stimulus = 0:1, n = count_trials)
  mixture2p <- c(kappa = log(8), thetat = stats::qlogis(0.75))
  ranking <- function(dist) {
    list(
      model = function() {
        bmm::sdt_ranking(paste0("k", 1:4), m = 4, dist = dist)
      },
      pars = c(d = 1), design = data.frame(n_trials = count_trials),
      adapter_type = "double", bmm_type = "integer"
    )
  }
  m3_pars <- c(c = 2, a = 0.5)
  list(
    mixture2p = list(
      model = function() bmm::mixture2p("y"), pars = mixture2p, n = 60,
      adapter_type = "double", bmm_type = "double"
    ),
    sdm = list(
      model = function() bmm::sdm("y"), pars = c(c = 2, kappa = 1.5), n = 60,
      adapter_type = "double", bmm_type = "double"
    ),
    ddm = list(
      model = function() bmm::ddm("rt", "response"),
      pars = c(drift = 1, bound = 0, ndt = -1.2, zr = 0), n = 60,
      adapter_type = "double", bmm_type = "double"
    ),
    cswald_simple = list(
      model = function() bmm::cswald("rt", "response", version = "simple"),
      pars = c(drift = 1.1, bound = 0, ndt = -1.2), n = 60,
      adapter_type = "double", bmm_type = "double"
    ),
    cswald_crisk = list(
      model = function() bmm::cswald("rt", "response", version = "crisk"),
      pars = c(drift = 1, bound = 0, ndt = -1.2), n = 60,
      adapter_type = "double", bmm_type = "double"
    ),
    sdt_yn = list(
      model = function() bmm::sdt_yn("k", "stimulus", "n"),
      pars = c(d = 1.2, criterion = 0.4), design = ids,
      adapter_type = "integer", bmm_type = "integer"
    ),
    sdt_yn_bias = list(
      model = function() bmm::sdt_yn("k", "stimulus", "n"),
      pars = c(d = 1.2, bias = 0.1), design = ids,
      adapter_type = "integer", bmm_type = "integer"
    ),
    sdt_yn_no_design = list(
      model = function() bmm::sdt_yn("k", "stimulus", "n"),
      # without a design the adapter draws the signal class first
      pars = c(d = 1.2, criterion = 0.4), n = count_trials,
      bmm_design = data.frame(stimulus = 1:0, n = count_trials),
      adapter_type = "integer", bmm_type = "integer"
    ),
    sdt_mafc = list(
      model = function() bmm::sdt_mafc("k", "n", m = 4),
      pars = c(d = 1), design = data.frame(n = count_trials),
      adapter_type = "integer", bmm_type = "integer"
    ),
    sdt_mafc_no_design = list(
      model = function() bmm::sdt_mafc("k", "n", m = 4),
      pars = c(d = 1), n = count_trials,
      bmm_design = data.frame(n = count_trials),
      adapter_type = "integer", bmm_type = "integer"
    ),
    sdt_ranking_gumbel = ranking("gumbel_min"),
    sdt_ranking_normal = c(
      ranking("normal"),
      list(pars = c(d = 1, sdratio = 0.2))
    ),
    m3_ss = list(
      model = function() {
        bmm::m3(
          resp_cats = c("corr", "other", "npl"), num_options = c(1, 4, 5),
          choice_rule = "softmax", version = "ss"
        )
      },
      pars = m3_pars, design = data.frame(n_trials = count_trials),
      adapter_type = "double", bmm_type = "integer"
    ),
    m3_cs = list(
      model = function() {
        bmm::m3(
          resp_cats = c("corr", "distc", "other", "disto", "npl"),
          num_options = c(1, 1, 3, 3, 5), choice_rule = "softmax",
          version = "cs"
        )
      },
      pars = c(c = 2, a = 1, f = 0.3),
      design = data.frame(n_trials = count_trials),
      adapter_type = "double", bmm_type = "integer"
    ),
    m3_custom = list(
      model = function() {
        bmm::m3(
          resp_cats = c("corr", "other", "npl"), num_options = c(1, 4, 5),
          choice_rule = "softmax", version = "custom",
          links = list(a = "identity", c = "identity")
        )
      },
      pars = c(a = 1, c = 2), design = data.frame(n_trials = count_trials),
      formula = function() {
        bmm::bmf(
          corr ~ b + a + c, other ~ b + a, npl ~ b,
          a ~ 1 + (1 | id), c ~ 1 + (1 | id)
        )
      },
      adapter_type = "double", bmm_type = "integer"
    )
  )
}

# one row, or one trial, per call
agreement_rows <- function() {
  lure <- data.frame(ss = 1:3, nt1 = c(NA, 1.2, -2.4), nt2 = c(NA, NA, 0.6))
  lure_distances <- cbind(lure, dist1 = c(NA, 1, 2), dist2 = c(NA, NA, 0.5))
  cases <- list(
    ezdm_3par = list(
      model = function() {
        bmm::ezdm("mean_rt", "var_rt", "n_upper", "n_trials", version = "3par")
      },
      pars = c(drift = 1.5, bound = 0, ndt = log(0.3)),
      design = data.frame(n_trials = 100)
    ),
    ezdm_4par = list(
      model = function() {
        bmm::ezdm(
          c("mu", "ml"), c("vu", "vl"), "n_upper", "n_trials",
          version = "4par"
        )
      },
      pars = c(drift = 1.5, bound = 0, ndt = log(0.3), zr = 0.2),
      design = data.frame(n_trials = 100)
    )
  )
  # with the numbers of options in columns each row is one trial, which the
  # adapter draws trial by trial and bmm draws by group of rows
  for (options in list(c(1, 3, 5), c(1, 4, 6))) {
    design <- data.frame(
      o1 = options[[1L]], o2 = options[[2L]], o3 = options[[3L]]
    )
    cases[[paste0("m3_options_", paste(options, collapse = "_"))]] <- list(
      model = function() {
        bmm::m3(
          resp_cats = c("corr", "other", "npl"),
          num_options = c("o1", "o2", "o3"), choice_rule = "softmax",
          version = "ss"
        )
      },
      pars = c(c = 2, a = 0.5), design = design,
      bmm_design = cbind(design, n_trials = 1)
    )
  }
  nt <- c("nt1", "nt2")
  circular <- list(
    mixture3p = list(
      model = function() {
        bmm::mixture3p("y", nt_features = nt, set_size = "ss")
      },
      pars = c(kappa = 2, thetat = 1.5, thetant = 0), lure = lure
    ),
    imm_full = list(
      model = function() {
        bmm::imm(
          "y",
          nt_features = nt, nt_distances = c("dist1", "dist2"),
          set_size = "ss", version = "full"
        )
      },
      pars = c(kappa = 2, a = -0.5, c = 0.5, s = 0.3), lure = lure_distances
    ),
    imm_bsc = list(
      model = function() {
        bmm::imm(
          "y",
          nt_features = nt, nt_distances = c("dist1", "dist2"),
          set_size = "ss", version = "bsc"
        )
      },
      pars = c(kappa = 2, c = 0.5, s = 0.3), lure = lure_distances
    ),
    imm_abc = list(
      model = function() {
        bmm::imm("y", nt_features = nt, set_size = "ss", version = "abc")
      },
      pars = c(kappa = 2, a = -0.5, c = 0.5), lure = lure
    )
  )
  for (key in names(circular)) {
    for (size in 1:3) {
      case <- circular[[key]]
      case$design <- case$lure[case$lure$ss == size, , drop = FALSE]
      rownames(case$design) <- NULL
      case$lure <- NULL
      cases[[paste0(key, "_set_size_", size)]] <- case
    }
  }
  cases
}

skip_if_no_agreement_models <- function() {
  skip_if_no_simulate_data()
  for (model in c(
    "mixture2p", "mixture3p", "imm", "sdm", "ddm", "cswald", "ezdm", "m3",
    "sdt_yn", "sdt_mafc", "sdt_ranking"
  )) {
    skip_if_no_bmm_model(model)
  }
}

# The adapter's data and bmm's under one seed, as one subject
agreement_draw <- function(case, seed) {
  model <- case$model()
  formula <- if (!is.null(case$formula)) case$formula()
  from_adapter <- simulate_recovery(
    model, case$pars,
    n_subjects = 1, n_trials = case$n %||% nrow(case$design),
    trial_design = case$design, formula = formula, seed = seed
  )$data
  direct <- withr::with_seed(
    seed,
    if (!is.null(formula)) {
      bmm::simulate_data(
        model, as.list(case$pars), case$design,
        formula = formula
      )
    } else {
      design <- case$bmm_design %||% case$design
      bmm::simulate_data(
        model, as.list(case$pars), design,
        n_trials = if (is.null(design)) case$n
      )
    }
  )
  list(adapter = from_adapter, bmm = direct)
}

# the columns bmm wrote: its own, minus the design's
agreement_columns <- function(case, drawn) {
  setdiff(names(drawn$bmm), names(case$bmm_design %||% case$design))
}

test_that("an adapter draws what bmm does for the same values and seed", {
  skip_if_no_agreement_models()
  cases <- agreement_whole()
  for (key in names(cases)) {
    case <- cases[[key]]
    for (seed in c(77, 78)) {
      drawn <- agreement_draw(case, seed)
      for (column in agreement_columns(case, drawn)) {
        expect_identical(
          as.numeric(drawn$adapter[[column]]), as.numeric(drawn$bmm[[column]]),
          info = paste(key, column, seed)
        )
      }
    }
  }
})

test_that("an adapter stores its columns as bmm does, or as documented", {
  skip_if_no_agreement_models()
  cases <- agreement_whole()
  for (key in names(cases)) {
    case <- cases[[key]]
    drawn <- agreement_draw(case, 77)
    for (column in agreement_columns(case, drawn)) {
      expect_identical(
        typeof(drawn$adapter[[column]]), case$adapter_type,
        info = paste(key, column, "adapter")
      )
      expect_identical(
        typeof(drawn$bmm[[column]]), case$bmm_type,
        info = paste(key, column, "bmm")
      )
    }
  }
})

test_that("a row-wise adapter draws what bmm does one row or trial at a time", {
  skip_if_no_agreement_models()
  cases <- agreement_rows()
  for (key in names(cases)) {
    case <- cases[[key]]
    for (seed in 1:20) {
      drawn <- agreement_draw(case, seed)
      for (column in agreement_columns(case, drawn)) {
        expect_identical(
          as.numeric(drawn$adapter[[column]]), as.numeric(drawn$bmm[[column]]),
          info = paste(key, column, seed)
        )
      }
    }
  }
})
