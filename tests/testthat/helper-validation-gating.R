# Stand-ins for the tests of #63 (the SBC tolerance and gating): a plan
# of them fits nothing.

#' The ezdm stand-in: a plan of it fills from the ezdm entry without bmm
#' @noRd
gating_model <- function() {
  links <- list(drift = "identity", bound = "log", ndt = "log")
  stub_bmmodel(names(links), links = links, class = "ezdm")
}

#' Every stage's key, by stage
#' @noRd
all_stage_keys <- function(plan) {
  stages <- validation_stage_table()$stage
  stats::setNames(
    vapply(stages, function(s) stage_input_hash(plan, s, list()), ""),
    stages
  )
}
