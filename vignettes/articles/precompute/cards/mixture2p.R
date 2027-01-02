# Precompute for the mixture2p validation card: the shipped
# validation_defaults("mixture2p") entry, run through every stage
# bmmtools has built, on the standard grid of 20 or 50 subjects and 30,
# 100 or 300 trials, 10 replications each, with mixtur as the agreement
# stage's reference.
#
# Needs bmm (1.4.1 or later), brms, cmdstanr, CmdStan and SBC. Run by hand
# from the package root, when the machine is otherwise idle:
#   Rscript vignettes/articles/precompute/cards/mixture2p.R
# run_validation() resumes by stage, so a rerun reads every stage whose
# inputs are unchanged and fits only what changed. Fits go to
# precompute/fits/cards/mixture2p/, which is not tracked. The result is
# stored as assets/cards/mixture2p.rds, from which the card renders
# without Stan.
#
# The reference is fitted to one of this run's cells, so the card takes
# two passes: this script, then precompute/references/mixture2p-mixtur.R,
# then this script again, which reruns the agreement stage only.

devtools::load_all()
started <- Sys.time()

## ---- plan
library(bmmtools)

# mixtur's estimates, once the reference script has stored them
reference_file <- "vignettes/articles/assets/references/mixture2p-mixtur.rds"
reference <- if (file.exists(reference_file)) readRDS(reference_file)
# every stage derives its seed from this one: recovery 2603, prior
# predictive 2604, SBC 2605
plan <- validation_plan("mixture2p", seed = 2603, reference = reference)
plan

## ---- run
result <- run_validation(
  plan,
  dir = "vignettes/articles/precompute/fits/cards/mixture2p"
)
result

## ---- store
source("vignettes/articles/precompute/cards/store.R")
result <- store_card_result(
  result, "vignettes/articles/assets/cards/mixture2p.rds"
)

print(as.data.frame(result$run_info))
cat(
  "minutes:", format(as.double(difftime(Sys.time(), started, units = "mins"))),
  "\n"
)
