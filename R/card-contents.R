# What a card prints beside the fields of its result. The template runs in a
# fresh R session and calls no bmmtools function, so whatever has to be chosen,
# judged or put into words is done here, and render_card() hands it over with
# the result.

# The result as its card reads it. A stage that is not "ok" shows no result: a
# stale one still holds one, made from other inputs than the plan's. A run whose
# numbers or verdicts could not be computed is stored without them.
card_result <- function(result) {
  ran <- result$stages$stage[result$stages$status == "ok"]
  result[setdiff(intersect(result$stages$stage, names(result)), ran)] <-
    list(NULL)
  numbers <- result$numbers %||% empty_card_numbers()
  result$numbers <- numbers[numbers$stage %in% ran, ]
  result$verdicts <- result$verdicts %||% empty_verdict_table()
  # every item of the guidance is read off the recovery's fits
  if (!"recovery" %in% ran) result$guidance <- NULL
  if (!is.null(result$changes)) {
    # not compared, as a number that only one of the two runs has
    result$changes$moved[!result$changes$stage %in% ran] <- NA
  }
  result
}

card_contents <- function(result) {
  cuts <- r_label_cuts()
  variables <- card_variables(result)
  checks <- card_checks(result)
  criteria <- card_criteria(result, checks, variables)
  list(
    checks = checks, criteria = criteria,
    settings = card_settings(result), rejudged = card_rejudged(result),
    lead = card_lead(result, checks, criteria, variables),
    fits = card_fits(result), variables = variables,
    calibration = card_calibration(result),
    # the lowest median r of each label of card_guidance()
    r_labels = data.frame(label = names(cuts), from = unname(cuts)),
    # the bar the data requirements are read off at, the plan's or the default
    read_off = plan_criteria(result$plan)[
      c("read_off_r_low", "read_off_n_subjects")
    ]
  )
}

# The version and settings of the plan's model in words: two cards of one model
# can differ in nothing else. An argument of the model's call is a setting when
# it is one value that names no column of the data. Without the prior check's
# data the two look alike, and only the version is left.
card_settings <- function(result) {
  columns <- names(attr(result$prior_predictive, "data"))
  call <- attr(result$plan$model, "call")
  given <- if (is.call(call) && !is.null(columns)) as.list(call)[-1L]
  is_setting <- vapply(given, function(value) {
    is.atomic(value) && length(value) == 1L && !is.na(value) &&
      !value %in% columns
  }, logical(1))
  given <- given[is_setting]
  given <- given[!names(given) %in% c("", "version")]
  version <- run_model_version(result)
  if (!version %in% c(NA, "NA")) {
    given <- c(list(version = version), given)
  }
  if (length(given) == 0L) {
    return(NULL)
  }
  paste(names(given), vapply(given, format, character(1)), collapse = ", ")
}

# Whether another bmmtools than the run's judged the result: "version", or
# "build" for a later state of the same development version, which shows only in
# a headline that is not the run's. NULL when the run's own judgement stands.
card_rejudged <- function(result) {
  judged_by <- result$judged_by
  if (is.null(judged_by)) {
    return(NULL)
  }
  run <- run_versions(result$run_info)[["bmmtools_version"]]
  if (!identical(as.character(judged_by), as.character(run))) {
    return("version")
  }
  first <- result$run_headline$text
  if (!is.null(first) && !identical(first, result$headline$text)) "build"
}

# One row per stage: whether it gates the headline, whether it has a
# criterion of its own, and the word its verdict rows add up to. A result
# stored before `gates` existed, and a stage without verdict rows, gate when
# they are required. A judged stage without verdict rows is one whose verdicts
# could not be computed: it has no verdict, rather than "met".
stage_outcomes <- function(stages, verdicts) {
  table <- validation_stage_table()
  reported <- table$stage[!table$judged]
  dplyr::bind_rows(lapply(seq_len(nrow(stages)), function(i) {
    stage <- stages$stage[[i]]
    rows <- if (!is.null(verdicts)) {
      verdicts[verdicts$stage == stage, , drop = FALSE]
    }
    judged <- !stage %in% reported
    verdict <- if (!identical(stages$status[[i]], "ok")) {
      NA_character_
    } else if (!judged) {
      "reported"
    } else if (length(rows$pass) == 0L) {
      NA_character_
    } else if (any(rows$pass %in% FALSE)) {
      "not met"
    } else if (anyNA(rows$pass)) {
      "not judged"
    } else {
      "met"
    }
    tibble::tibble(
      stage = stage,
      gates = if ("gates" %in% names(rows) && nrow(rows) > 0L) {
        rows$gates[[1L]]
      } else {
        stages$required[[i]]
      },
      judged = judged,
      verdict = verdict
    )
  }))
}

# The card's words for what stage_outcomes() finds
card_verdict_words <- c(
  met = "Passed", "not met" = "Not passed", "not judged" = "Not judged",
  reported = "Reported"
)

# The stages as the card lists them: stage_outcomes() with the `question` each
# check asks, its `name`, the `group` it stands in, the `word` and `tone` of its
# row, whether the stored headline names it (`behind`) and whether its fold is
# `open`. `gating` says why a stage that was to run counts otherwise than its
# being required suggests: "default" or "plan" when it is only reported,
# "extra" when the plan lets it count.
card_checks <- function(result) {
  stages <- result$stages
  words <- tibble::tribble(
    ~stage, ~name, ~question,
    "run_record", "Run record", "",
    "prior_predictive", "Prior predictive check",
    "Do the priors produce plausible data?",
    "sbc", "Simulation-based calibration", "Is the stated uncertainty right?",
    "recovery", "Parameter recovery", "Do the fits return the true values?",
    "computation", "Computation", "Does the sampler work reliably?",
    "identifiability", "Identifiability",
    "Do the data determine the parameters?",
    "individual_differences", "Individual differences",
    "Are correlations between parameters recovered?",
    "data_requirements", "Data requirements",
    "How many trials does a study need?",
    "agreement", "Agreement", "Does it agree with another implementation?",
    "model_recovery", "Model recovery",
    "Can it be told apart from other models?",
    "posterior_checks", "Posterior checks",
    "Do single fits pass further model checks?"
  )
  out <- stage_outcomes(stages, result$verdicts)
  out$name <- words$name[match(out$stage, words$stage)]
  out$question <- words$question[match(out$stage, words$stage)]
  out$status <- stages$status
  out$state <- paste0(
    toupper(substr(out$status, 1L, 1L)), substring(out$status, 2L)
  )
  ok <- out$status == "ok"
  failed <- out$status == "failed"
  # a stage without a criterion of its own that the plan lets gate is never
  # judged, and the stored headline says so
  open <- is.na(out$verdict) | (out$gates & out$verdict %in% "reported")
  out$verdict[ok & open] <- "not judged"

  out$planned <- out$status %in% c("ok", "failed", "skipped", "stale")
  out$gating <- dplyr::case_when(
    !out$planned | stages$required == out$gates ~ NA_character_,
    out$gates ~ "extra",
    out$stage %in% names(result$plan$gating) ~ "plan",
    TRUE ~ "default"
  )
  out$behind <- out$stage %in% unlist(result$headline$stages)
  # of several stages without a result, a failed one is the reason
  out$open <- out$behind & (ok | failed | !any(failed & out$behind))
  out$group <- dplyr::case_when(
    out$stage == "run_record" ~ NA_character_,
    ok & out$gates ~ "Count for the verdict",
    ok ~ "Reported, do not change the verdict",
    out$behind ~ "Needed for a verdict, without a result",
    TRUE ~ "Not run or not applicable"
  )
  out$word <- dplyr::case_when(
    ok ~ unname(card_verdict_words[out$verdict]),
    out$status == "not built" ~ "Not run",
    TRUE ~ out$state
  )
  out$tone <- dplyr::case_when(
    out$verdict == "met" ~ "good",
    out$verdict == "not met" | failed ~ "bad",
    TRUE ~ "none"
  )
  # the answer to "how many trials" is the number, when there is one
  read_off <- result$verdicts$value[
    result$verdicts$stage == "data_requirements"
  ][1L]
  at <- which(ok & out$stage == "data_requirements" & !is.na(read_off))
  if (length(at) == 1L) {
    number <- paste(shown_value(read_off), "trials")
    met <- out$tone[[at]] == "good"
    out$word[[at]] <- if (met) {
      number
    } else {
      paste0(number, ", ", tolower(out$word[[at]]))
    }
    if (met && !out$gates[[at]]) out$tone[[at]] <- "none"
  }
  out
}

# The verdict rows in short form. A result stored before its verdicts had one
# prints the full sentence as `label`, with `short` FALSE.
card_criteria <- function(result, checks, variables) {
  rows <- result$verdicts
  label <- rows[["label"]] %||% rep(NA_character_, nrow(rows))
  shown <- rows[["shown"]] %||% rep(NA_character_, nrow(rows))
  plain <- which(is.na(shown))
  shown[plain] <- vapply(rows$value[plain], shown_value, character(1))
  # the calibration's note names the draws outside the band
  note <- vapply(strsplit(rows$note, ", ", fixed = TRUE), function(draws) {
    at <- match(draws, variables$variable)
    if (anyNA(at)) {
      return(paste(draws, collapse = ", "))
    }
    paste(variables$text[at], collapse = "; ")
  }, character(1))
  state <- ifelse(rows$pass, "met", "not met")
  at <- match(rows$stage, checks$stage)
  state[is.na(state)] <- ifelse(
    checks$judged[at] | checks$gates[at], "not judged", "reported"
  )[is.na(state)]
  tibble::tibble(
    stage = rows$stage, short = !is.na(label),
    label = ifelse(is.na(label), rows$criterion, label),
    shown = shown, needed = rows[["needed"]] %||% NA_character_,
    word = unname(card_verdict_words[state]), pass = rows$pass,
    note = ifelse(is.na(rows$note), NA_character_, note)
  )
}

# The sentence under the verdict. The state and the stages behind it are the
# stored headline's; the reasons are the criteria that were missed.
card_lead <- function(result, checks, criteria, variables) {
  state <- result$headline$state
  behind <- checks[checks$behind, ]
  list_of <- function(x) cli::ansi_collapse(x, last = " and ")
  if (identical(state, "incomplete") && nrow(behind) == 0L) {
    # every stage ran, and what is read off them failed: run_validation()
    # writes the error into the headline
    return(sub(
      "(?s)^incomplete \\(no verdicts: (.*?)[.\\s]*\\)$",
      "No verdict yet: \\1.", result$headline$text,
      perl = TRUE
    ))
  }
  if (identical(state, "incomplete")) {
    order <- unique(c("Failed", "Stale", "Skipped", behind$state))
    named <- split(behind$name, factor(behind$state, order), drop = TRUE)
    return(paste0(
      "No verdict yet: ", nrow(behind), " required ",
      if (nrow(behind) == 1L) "check has" else "checks have",
      " no result for this plan. ",
      paste0(
        names(named), ": ", vapply(named, list_of, character(1)), ".",
        collapse = " "
      )
    ))
  }

  counted <- checks[checks$group %in% "Count for the verdict", ]
  n <- nrow(counted)
  of_them <- function(k) {
    if (n == 1L) {
      return("The one check that counts for the verdict")
    }
    share <- if (k == n) paste("All", n) else paste(k, "of", n)
    paste(share, "checks that count for the verdict")
  }
  were <- function(k) if (k == 1L) "was" else "were"
  if (identical(state, "validated")) {
    if (n == 0L) {
      return("Under this plan no check counts for the verdict.")
    }
    return(paste(of_them(n), were(n), "passed."))
  }

  # one check with its reasons, several with the first of each; the folds of
  # the checks hold them all
  most <- if (nrow(behind) == 1L) 2L else 1L
  named <- vapply(seq_len(nrow(behind)), function(i) {
    rows <- criteria[criteria$stage == behind$stage[[i]], ]
    missed <- rows[rows$pass %in% FALSE & rows$short, ]
    why <- if (!behind$judged[[i]]) {
      "it has no criterion of its own"
    } else if (nrow(missed) == 0L) {
      unique(sub("^not judged: ", "", rows$note[is.na(rows$pass)]))
    } else {
      paste0(
        tolower(substr(missed$label, 1L, 1L)), substring(missed$label, 2L),
        ifelse(grepl(": ", missed$label, fixed = TRUE), ", ", ": "),
        missed$shown, if (most > 1L) paste(", needed:", missed$needed)
      )
    }
    left <- variables$text[variables$outside]
    if (most > 1L && behind$stage[[i]] == "sbc" && length(left) > 0L) {
      if (length(left) > 3L) {
        left <- c(left[1:2], paste(length(left) - 2L, "more"))
      }
      why[[1L]] <- paste(
        "outside the expected range:", paste(left, collapse = "; ")
      )
    }
    why <- why[!is.na(why)]
    if (length(why) == 0L) {
      return(behind$name[[i]])
    }
    paste0(
      behind$name[[i]], " (", paste(utils::head(why, most), collapse = "; "),
      if (length(why) > most) ", and more", ")"
    )
  }, character(1))
  passed <- sum(counted$verdict == "met")
  open <- sum(counted$verdict == "not judged" & !counted$behind)
  paste0(
    of_them(nrow(behind)), " ",
    if (identical(state, "not judged")) {
      "could not be judged"
    } else {
      paste(were(nrow(behind)), "not passed")
    },
    ": ", list_of(named), ".",
    if (open > 0L) {
      sprintf(
        " Of the others, %d %s passed and %d could not be judged.",
        passed, were(passed), open
      )
    } else if (passed == 1L) {
      " The other was passed."
    } else if (passed > 1L) {
      sprintf(" The other %d were passed.", passed)
    }
  )
}

# The estimates and intervals behind the recovery's population and SD rows,
# with the design's label and the text a table prints; NULL without a recovery
card_fits <- function(result) {
  recovery <- result$recovery
  if (is.null(recovery)) {
    return(NULL)
  }
  rows <- as.data.frame(recovery)
  rows <- rows[
    rows$level %in% c("population", "sd") & !is.na(rows$estimate), ,
    drop = FALSE
  ]
  printed <- function(x, bar = NA_real_) {
    text <- mapply(shown_value, x, bar)
    ifelse(is.na(text), "\u2013", text)
  }
  tibble::tibble(
    level = rows$level, term = rows$term,
    condition = unname(design_labels(result$plan$grid)[rows$condition]),
    replication = rows$replication, estimate = rows$estimate,
    low = rows$ci_low, high = rows$ci_high, truth = rows$true_value,
    covered = rows$covered,
    text = paste0(
      printed(rows$estimate), " (", printed(rows$ci_low, rows$true_value),
      " to ", printed(rows$ci_high, rows$true_value), ")"
    )
  )
}

# The variables the calibration ranked: `text` names each by its parameter,
# `outside` says whether its curve leaves the band
card_variables <- function(result) {
  numbers <- result$numbers
  rows <- numbers[numbers$metric == "outside_band", ]
  out <- sbc_variable_terms(result$plan$model, rows$term)
  kind <- c(
    population = "population mean", sd = "between-subject SD",
    cor = "correlation"
  )[out$level]
  # "r_id__kappa[3,Intercept]" is the kappa of subject 3
  subject <- sub("^.*\\[(.+),[^,]*\\]$", "subject \\1", out$variable)
  kind <- ifelse(out$level %in% "subject", subject, kind)
  out$text <- ifelse(
    is.na(out$level), out$variable,
    paste0(gsub("__", " \u2013 ", out$term), ", ", kind)
  )
  out$outside <- rows$value %in% 1
  out
}

# The calibration's curves and band at each grid point, from the source of its
# verdict, or `reason`, why the card has none. The band is computed again here,
# by the SBC installed now; when it does not reproduce the stored rows, a
# curve drawn from it would contradict the verdict beside it.
card_calibration <- function(result) {
  if (is.null(result$sbc)) {
    return(NULL)
  }
  curves <- sbc_ecdf_curves(
    result$sbc, plan_criteria(result$plan)$sbc_ecdf_prob
  )
  if (!is.data.frame(curves)) {
    return(list(reason = attr(curves, "reason")))
  }
  stored <- result$numbers[result$numbers$metric == "outside_band", ]
  if (nrow(stored) == 0L) {
    return(list(reason = "the stored result has no verdict on them"))
  }
  left <- unique(curves$variable[curves$outside])
  if (!setequal(left, stored$term[stored$value == 1])) {
    return(list(reason = paste(
      "the installed SBC gives another expected range than the one the",
      "verdict was read from"
    )))
  }
  list(curves = curves)
}
