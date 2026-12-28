# Stand-ins for the SBC tolerance and gating tests: a plan of them fits nothing

# The ezdm stand-in: a plan of it fills from the ezdm entry without bmm
gating_model <- function() {
  links <- list(drift = "identity", bound = "log", ndt = "log")
  stub_bmmodel(names(links), links = links, class = "ezdm")
}

# Every stage's key, by stage
all_stage_keys <- function(plan) {
  stages <- validation_stage_table()$stage
  stats::setNames(
    vapply(stages, function(s) stage_input_hash(plan, s, list()), ""),
    stages
  )
}
