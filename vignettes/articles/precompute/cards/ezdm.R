# Precompute for the ezdm validation card: the shipped
# validation_defaults("ezdm") entry, run through every stage bmmtools has
# built, on the standard grid of 20 or 50 subjects and 30, 100 or 300
# trials, 10 replications each.
#
# Needs bmm (1.4.1 or later), brms, cmdstanr, CmdStan and SBC. Run by hand
# from the package root, when the machine is otherwise idle:
#   Rscript vignettes/articles/precompute/cards/ezdm.R
# run_validation() resumes by stage, so a rerun reads every stage whose
# inputs are unchanged and fits only what changed. Fits go to
# precompute/fits/cards/ezdm/, which is not tracked. The result is stored
# as assets/cards/ezdm.rds, from which the card renders without Stan.

devtools::load_all()
started <- Sys.time()

## ---- plan
library(bmmtools)

# every stage derives its seed from this one: recovery 2603, prior
# predictive 2604, SBC 2605
plan <- validation_plan("ezdm", seed = 2603)
plan

## ---- run
result <- run_validation(
  plan,
  dir = "vignettes/articles/precompute/fits/cards/ezdm"
)
result

## ---- store
source("vignettes/articles/precompute/cards/store.R")
result <- store_card_result(
  result, "vignettes/articles/assets/cards/ezdm.rds"
)

print(as.data.frame(result$run_info))
cat(
  "minutes:", format(as.double(difftime(Sys.time(), started, units = "mins"))),
  "\n"
)
