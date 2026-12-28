# Precompute for vignettes/articles/design-check.Rmd: a design check of
# bmm's EZ diffusion model with a manipulation that lowers the drift rate,
# at 20, 50 and 100 subjects and 50 trials per condition.
#
# Needs bmm (1.4.2 or later), brms, cmdstanr, CmdStan and devtools. Run by
# hand from the package root, when the machine is otherwise idle:
#   Rscript vignettes/articles/precompute/design-check.R
# Fits go to precompute/fits/design-check-ezdm/, which is not tracked; a
# second run with the same arguments reads them. The result is stored as
# assets/design-check.rds, from which the article renders without Stan.
#
# Why these values:
# - pars: drift 1.5, bound 1 and ndt 0.3 s are the package's values for this
#   model, validation_defaults("ezdm").
# - drift in the hard condition, 1.3: a small effect, 3 percentage points of
#   accuracy by the EZ equations.
# - bound and ndt: one value each, since the manipulation changes neither.
# - sds: the package's values for this model, as above.
# - effect_sds: half of sds, so that subjects differ less in their effect
#   than in their level.
# - n_subjects: 20 and 50 as in the package's grid for this model, and twice
#   the larger one.
# - n_trials: 50 per condition, a session of 100 short trials.
# - reps: the default of design_check().

devtools::load_all()
fits_dir <- "vignettes/articles/precompute/fits/design-check-ezdm"

## ---- run
library(bmmtools)

x <- design_check(
  bmm::ezdm(
    mean_rt = "mean_rt", var_rt = "var_rt",
    n_upper = "n_upper", n_trials = "n_trials"
  ),
  pars = list(drift = c(easy = 1.5, hard = 1.3), bound = 1, ndt = 0.3),
  n_subjects = c(20, 50, 100), n_trials = 50,
  sds = c(drift = 0.3, bound = 0.2, ndt = 0.2),
  effect_sds = c(drift = 0.15, bound = 0.1, ndt = 0.1),
  reps = 50, dir = fits_dir, seed = 2718,
  chains = 4, iter = 2000, warmup = 1000, cores = 4,
  backend = "cmdstanr", refresh = 0, silent = 2
)

## ---- smallest
# the rows of the drift effect, from the fits that converged
drift_effect <- x[
  x$level == "effect" & x$term == "drift_condition1" &
    x$converged %in% TRUE,
]
smallest_design(
  drift_effect,
  target = c(detected = 0.8), along = "n_subjects", by = NULL
)

## ---- store
# The subject rows are most of the object, and the article reads only their
# summary: it is stored with the report, and the rows are left out. The run
# record names the machine and the fit paths name the folder; the stored
# copy carries neither.
report <- format(x)
# minutes from start to end of the calls that fitted something: the fit
# times leave out compiling the model, simulating and scoring
calls <- attr(x, "run_info")
calls <- calls[calls$n_cells > calls$n_reused, ]
run_minutes <- sum(as.double(
  difftime(calls$ended, calls$started, units = "mins")
))
subjects <- x[x$level == "subject" & x$converged %in% TRUE, ]
individual <- as.data.frame(summary(subjects))[
  c(
    "condition", "n_subjects", "term", "n_replications", "r", "r_low",
    "r_high", "reliability_true"
  )
]
# r of the summary is an average over the replications, and its interval that
# of the average. What one study gives is the spread of r over the
# replications, here its middle 90 %.
per_study <- vapply(
  split(subjects, ~ condition + term + replication, drop = TRUE),
  function(d) stats::cor(d$estimate, d$true_value), 1
)
study <- strsplit(names(per_study), ".", fixed = TRUE)
study <- vapply(study, function(s) paste(s[[1]], s[[2]]), "")
spread <- tapply(per_study, study, stats::quantile, probs = c(0.05, 0.95))
spread <- spread[paste(individual$condition, individual$term)]
individual$study_low <- vapply(spread, `[[`, 1, 1L, USE.NAMES = FALSE)
individual$study_high <- vapply(spread, `[[`, 1, 2L, USE.NAMES = FALSE)
fit_files <- list.files(fits_dir, recursive = TRUE, full.names = TRUE)
small <- x[x$level %in% c("effect", "population"), ]
attr(small, "subject_means") <- NULL
attr(small, "run_info") <- NULL
root <- paste0(normalizePath("."), "/")
cells <- attr(small, "cells")
cells$file <- sub(root, "", cells$file, fixed = TRUE)
attr(small, "cells") <- cells
echo <- attr(small, "design_check")
echo$grid_args$dir <- NULL
attr(small, "design_check") <- echo
info <- run_info()
results <- list(
  x = small,
  report = report,
  individual = individual,
  run_minutes = run_minutes,
  disk_bytes = sum(file.size(fit_files)),
  toolchain = c(
    R = as.character(getRversion()),
    bmmtools = info$bmmtools_version,
    bmm = as.character(utils::packageVersion("bmm")),
    brms = as.character(utils::packageVersion("brms")),
    cmdstanr = as.character(utils::packageVersion("cmdstanr")),
    CmdStan = as.character(cmdstanr::cmdstan_version())
  )
)

bytes <- serialize(results, NULL)
leaks <- c(root, "/Users/", Sys.info()[["user"]], Sys.info()[["nodename"]])
found <- vapply(leaks, function(s) {
  length(grepRaw(s, bytes, fixed = TRUE, all = TRUE))
}, 1L)
if (any(found > 0L)) {
  stop(
    "The result still names the machine or folder: ",
    paste(names(found)[found > 0L], found[found > 0L], collapse = ", ")
  )
}
asset <- "vignettes/articles/assets/design-check.rds"
saveRDS(results, asset, compress = "xz")
cat(
  "stored", file.size(asset), "bytes; fit minutes",
  format(sum(cells$fit_seconds) / 60), "of", format(run_minutes), "\n"
)
