# The steps of .github/workflows/cards.yaml, as functions with a command-line
# entry so each runs on a laptop the way it runs on the runner.
#
# Each command takes `--name=value` options:
# plans reads bmm-dir, leg (develop or release), bmm-ref and out;
# stale reads plans (a folder of tables), cards-dir, description (the
# DESCRIPTION file), out, and optionally only-cards (names separated by
# commas) and only-leg; issues reads plans, stale, cards-dir, out-dir, and
# optionally existing (the open issues as JSON, for a dry run) and the flag
# --dry-run.
#
# `plans` runs code from the bmm repository, so it is the only step that needs
# bmm and bmmtools. `stale` and `issues` read tables and JSON as data and run
# no bmm code; they need jsonlite, and `issues` needs the gh command unless
# `--dry-run` is given.
#
# From a checkout, `pkgload::load_all()` then `source()` this file and call
# `cards_main()` to use the bmmtools of the working tree.

bmm_repo <- "https://github.com/popov-lab/bmm"
bmm_site <- "https://venpopov.com/bmm"
card_site <- "https://www.gfrischkorn.org/bmmtools"
card_label <- "validation-card"

# The legs and where a leg's published summary lives under the cards folder
card_legs <- c(develop = "develop", release = "")

# A message as one line of text: no colour codes, no line breaks, and the
# directory of the bmm checkout (a runner path) replaced
one_line <- function(x, dir = NULL) {
  x <- gsub("\033\\[[0-9;]*m", "", paste(x, collapse = " "))
  if (!is.null(dir)) {
    x <- gsub(normalizePath(dir, mustWork = FALSE), "bmm", x, fixed = TRUE)
  }
  trimws(gsub("\\s+", " ", x))
}

# One row per plan file of the bmm checkout and leg. A file that does not
# source is a row with its message: a plan can use what only a newer bmm has.
cards_plans <- function(bmm_dir, leg, bmm_ref, out) {
  stopifnot(leg %in% names(card_legs))
  files <- sort(list.files(
    file.path(bmm_dir, "tests", "recovery"), "\\.R$",
    full.names = TRUE
  ))
  bmm_version <- as.character(utils::packageVersion("bmm"))
  options(cli.num_colors = 1L)
  rows <- lapply(files, function(file) {
    plan <- tryCatch(
      {
        value <- source(file, local = new.env(parent = globalenv()))$value
        if (!inherits(value, "bmmtools_validation_plan")) {
          stop("the file does not return a validation plan", call. = FALSE)
        }
        value
      },
      error = function(e) e
    )
    sourced <- !inherits(plan, "error")
    model <- if (sourced) plan$model_name else ""
    # the help page of the model, only when bmm has a page of that name
    page_file <- file.path(bmm_dir, "man", paste0(model, ".Rd"))
    data.frame(
      card = sub("\\.R$", "", basename(file)),
      leg = leg,
      bmm_version = bmm_version,
      bmm_ref = bmm_ref,
      sources = as.character(sourced),
      error = if (sourced) "" else one_line(conditionMessage(plan), bmm_dir),
      plan_hash = if (sourced) plan$hash else "",
      seed = if (sourced) format(plan$seed, digits = 15) else "",
      model = model,
      help_page = if (nzchar(model) && file.exists(page_file)) model else "",
      stringsAsFactors = FALSE
    )
  })
  table <- do.call(rbind, rows)
  if (is.null(table)) {
    table <- data.frame(
      card = character(), leg = character(), bmm_version = character(),
      bmm_ref = character(), sources = character(), error = character(),
      plan_hash = character(), seed = character(), model = character(),
      help_page = character()
    )
  }
  utils::write.csv(table, out, row.names = FALSE)
  invisible(table)
}

read_plans <- function(dir) {
  files <- sort(list.files(dir, "\\.csv$", full.names = TRUE))
  tables <- lapply(files, utils::read.csv,
    colClasses = "character", na.strings = character()
  )
  do.call(rbind, tables)
}

# The path of a card's published summary under the cards folder
summary_path <- function(cards_dir, card, leg) {
  file.path(cards_dir, card_legs[[leg]], paste0(card, ".json"))
}

# A JSON scalar as text; null and absent are NA
json_text <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x[[1L]])) {
    return(NA_character_)
  }
  as.character(x[[1L]])
}

read_summary <- function(path) {
  tryCatch(
    jsonlite::read_json(path, simplifyVector = FALSE),
    error = function(e) NULL
  )
}

same_text <- function(a, b) {
  if (is.na(a) || is.na(b)) {
    return(is.na(a) && is.na(b))
  }
  identical(a, b)
}

same_number <- function(a, b) {
  a <- suppressWarnings(as.numeric(a))
  b <- suppressWarnings(as.numeric(b))
  if (is.na(a) || is.na(b)) {
    return(is.na(a) && is.na(b))
  }
  isTRUE(all.equal(a, b, tolerance = 0))
}

# The reasons a published summary no longer describes the plan as sourced now.
# The bmm commit is compared on the develop leg only: a released bmm has none.
stale_reasons <- function(row, summary, bmmtools_version) {
  differs <- c(
    "plan hash" = !same_text(row$plan_hash, json_text(summary$plan$hash)),
    "plan seed" = !same_number(row$seed, json_text(summary$plan$seed)),
    "bmm version" = !same_text(row$bmm_version, json_text(summary$bmm_version)),
    "bmm commit" = row$leg == "develop" &&
      !same_text(row$bmm_ref, json_text(summary$bmm_ref)),
    "bmmtools release" =
      !same_text(bmmtools_version, json_text(summary$bmmtools_version))
  )
  names(differs)[differs]
}

# current, stale (with its reasons), missing, or does not source, per row of
# the plan tables; the filters keep the rows a manual run asked for
cards_stale <- function(plans_dir, cards_dir, description, out,
                        only_cards = character(), only_leg = "") {
  if (!file.exists(description)) {
    stop("no DESCRIPTION at '", description, "'.", call. = FALSE)
  }
  bmmtools_version <- read.dcf(description, "Version")[[1L]]
  plans <- read_plans(plans_dir)
  if (is.null(plans)) {
    stop("no plan table (.csv) in '", plans_dir, "'.", call. = FALSE)
  }
  if (length(only_cards)) {
    plans <- plans[plans$card %in% only_cards, , drop = FALSE]
  }
  if (nzchar(only_leg)) {
    plans <- plans[plans$leg == only_leg, , drop = FALSE]
  }
  rows <- lapply(seq_len(nrow(plans)), function(i) {
    row <- plans[i, , drop = FALSE]
    path <- summary_path(cards_dir, row$card, row$leg)
    summary <- if (file.exists(path)) read_summary(path)
    reasons <- character()
    state <- if (row$sources != "TRUE") {
      "does not source"
    } else if (!file.exists(path)) {
      "missing"
    } else if (is.null(summary)) {
      reasons <- "summary file unreadable"
      "stale"
    } else {
      reasons <- stale_reasons(row, summary, bmmtools_version)
      if (length(reasons)) "stale" else "current"
    }
    data.frame(
      card = row$card, leg = row$leg, state = state,
      reasons = paste(reasons, collapse = "; "),
      summary = if (state %in% c("current", "stale")) path else "",
      stringsAsFactors = FALSE
    )
  })
  table <- do.call(rbind, rows)
  if (is.null(table)) {
    table <- data.frame(
      card = character(), leg = character(), state = character(),
      reasons = character(), summary = character()
    )
  }
  utils::write.csv(table, out, row.names = FALSE)
  invisible(table)
}

# red: the card's own headline; the plan states what gates it
headline_kind <- function(state) {
  if (state %in% c("not validated", "incomplete")) {
    "red"
  } else if (identical(state, "validated")) {
    "green"
  } else if (identical(state, "not judged")) {
    "not judged"
  } else {
    "unrecognised"
  }
}

# A bmm version is text from a summary: only what a version looks like enters
# a title
safe_version <- function(x) {
  if (!is.na(x) && grepl("^[0-9][0-9A-Za-z.+-]*$", x)) x else "unknown"
}

issue_title <- function(card, leg, version) {
  paste0(
    "Validation card red: ", card, " (bmm ",
    if (leg == "develop") "develop" else safe_version(version), ")"
  )
}

# What a person reading the issue needs from the summary; every field is the
# summary's, whose stored messages carry no path
red_body <- function(summary, row, plan_row) {
  headline <- summary$headline
  lines <- c(
    paste0("**", json_text(headline$state), "**: ", json_text(headline$text)),
    ""
  )
  failed <- list()
  skipped <- list()
  for (stage in summary$stages) {
    for (verdict in stage$verdicts) {
      if (isFALSE(verdict$pass)) {
        note <- json_text(verdict$note)
        failed[[length(failed) + 1L]] <- paste0(
          "- ", stage$title, ": ", verdict$criterion, " (value ",
          format(json_text(verdict$value)),
          if (!is.na(note) && nzchar(note)) paste0("; ", note), ")"
        )
      }
    }
    if (stage$status %in% c("failed", "skipped")) {
      skipped[[length(skipped) + 1L]] <- paste0(
        "- ", stage$title, " (", stage$status, "): ", json_text(stage$reason)
      )
    }
  }
  if (length(failed)) {
    lines <- c(lines, "Criteria not met:", "", unlist(failed), "")
  }
  if (length(skipped)) {
    lines <- c(
      lines, "Stages that failed or were skipped:", "", unlist(skipped), ""
    )
  }
  ref <- json_text(summary$bmm_ref)
  plan_ref <- if (is.na(ref)) plan_row$bmm_ref else ref
  lines <- c(
    lines,
    "Run:",
    "",
    paste0(
      "- bmm ", json_text(summary$bmm_version),
      if (!is.na(ref)) paste0(" at ", ref)
    ),
    paste0("- bmmtools ", json_text(summary$bmmtools_version)),
    paste0(
      "- plan version ", json_text(summary$plan$version), ", hash ",
      json_text(summary$plan$hash)
    ),
    "",
    "Links:",
    "",
    paste0(
      "- plan file: ", bmm_repo, "/blob/", plan_ref, "/tests/recovery/",
      row$card, ".R"
    )
  )
  if (nzchar(plan_row$help_page)) {
    lines <- c(lines, paste0(
      "- model help page: ", bmm_site, "/reference/", plan_row$help_page,
      ".html"
    ))
  }
  lines <- c(lines, paste0(
    "- summary: ", card_site, "/cards/",
    if (row$leg == "develop") "develop/", row$card, ".json"
  ))
  lines
}

green_comment <- function(summary) {
  ref <- json_text(summary$bmm_ref)
  paste0(
    "green at bmm ", json_text(summary$bmm_version),
    if (!is.na(ref)) paste0(" ", ref)
  )
}

read_existing <- function(path) {
  issues <- jsonlite::read_json(path, simplifyVector = FALSE)
  data.frame(
    number = vapply(issues, function(i) as.integer(i$number), integer(1)),
    title = vapply(issues, function(i) as.character(i$title), character(1)),
    stringsAsFactors = FALSE
  )
}

# Runs gh without a shell between this script and its arguments being read as
# commands: every argument is quoted for sh
run_gh <- function(args, stdout = "") {
  status <- system2("gh", shQuote(args), stdout = stdout)
  if (!identical(status, 0L)) {
    stop("gh ", args[[1L]], " ", args[[2L]], " failed (exit ", status, ").",
      call. = FALSE
    )
  }
  invisible(status)
}

# Decides per card and leg what is red, writes what each issue would say and,
# unless `dry_run`, opens or comments it with gh. Returns the table of actions.
cards_issues <- function(plans_dir, stale_file, cards_dir, out_dir,
                         existing = NULL, dry_run = FALSE) {
  plans <- read_plans(plans_dir)
  stale <- utils::read.csv(stale_file,
    colClasses = "character", na.strings = character()
  )
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dry_run) {
    existing <- file.path(out_dir, "existing-issues.json")
    run_gh(c(
      "issue", "list", "--label", card_label, "--state", "open",
      "--limit", "500", "--json", "number,title"
    ), stdout = existing)
  }
  open_issues <- if (!is.null(existing)) {
    read_existing(existing)
  } else {
    data.frame(number = integer(), title = character())
  }

  actions <- lapply(seq_len(nrow(stale)), function(i) {
    row <- stale[i, , drop = FALSE]
    plan_row <- plans[plans$card == row$card & plans$leg == row$leg, ,
      drop = FALSE
    ][1L, ]
    summary <- if (nzchar(row$summary)) read_summary(row$summary)
    kind <- if (is.null(summary)) {
      ""
    } else {
      headline_kind(json_text(summary$headline$state))
    }
    title <- NA_character_
    action <- "none"
    number <- NA_integer_
    body <- ""
    if (kind %in% c("red", "green")) {
      title <- issue_title(
        row$card, row$leg, json_text(summary$bmm_version)
      )
      number <- open_issues$number[match(title, open_issues$title)]
      body <- file.path(out_dir, paste0(row$card, "-", row$leg, ".md"))
      if (kind == "red") {
        writeLines(c(red_body(summary, row, plan_row)), body)
        action <- if (is.na(number)) "open" else "comment"
      } else if (!is.na(number)) {
        writeLines(green_comment(summary), body)
        action <- "comment green"
      } else {
        body <- ""
      }
    }
    data.frame(
      card = row$card, leg = row$leg, state = row$state,
      reasons = row$reasons, headline = kind, action = action,
      title = title, number = number, body = body,
      stringsAsFactors = FALSE
    )
  })
  actions <- do.call(rbind, actions)
  if (is.null(actions)) {
    actions <- data.frame(
      card = character(), leg = character(), state = character(),
      reasons = character(), headline = character(), action = character(),
      title = character(), number = integer(), body = character()
    )
  }
  utils::write.csv(actions, file.path(out_dir, "actions.csv"),
    row.names = FALSE
  )

  summary_lines <- run_summary(actions)
  writeLines(summary_lines, file.path(out_dir, "summary.md"))

  needs_label <- any(actions$action != "none")
  if (!dry_run && needs_label) {
    labels <- tempfile(fileext = ".json")
    run_gh(c("label", "list", "--limit", "500", "--json", "name"),
      stdout = labels
    )
    names <- vapply(
      jsonlite::read_json(labels, simplifyVector = FALSE),
      function(l) l$name, character(1)
    )
    if (!card_label %in% names) {
      message <- paste0(
        "The label `", card_label, "` does not exist in this repository, ",
        "so no issue was opened or commented. Create the label and run the ",
        "workflow again."
      )
      writeLines(
        c(summary_lines, "", message), file.path(out_dir, "summary.md")
      )
      stop(message, call. = FALSE)
    }
  }
  if (!dry_run) {
    for (i in seq_len(nrow(actions))) {
      a <- actions[i, ]
      if (a$action == "open") {
        run_gh(c(
          "issue", "create", "--label", card_label, "--title", a$title,
          "--body-file", a$body
        ))
      } else if (a$action %in% c("comment", "comment green")) {
        run_gh(c(
          "issue", "comment", as.character(a$number), "--body-file", a$body
        ))
      }
    }
  }
  invisible(actions)
}

# The run summary: one line per card and leg, then the counts
run_summary <- function(actions) {
  state <- ifelse(actions$state == "stale",
    paste0("stale (", actions$reasons, ")"), actions$state
  )
  verdict <- ifelse(nzchar(actions$headline), actions$headline, "-")
  issue <- ifelse(actions$action == "none", "-", actions$action)
  count <- function(x) sum(x)
  c(
    "## Validation cards",
    "",
    paste0(
      "- current: ", count(actions$state == "current"),
      ", stale: ", count(actions$state == "stale"),
      ", missing: ", count(actions$state == "missing"),
      ", does not source: ", count(actions$state == "does not source"),
      ", red: ", count(actions$headline == "red")
    ),
    "",
    "| card | leg | state | headline | issue |",
    "|---|---|---|---|---|",
    if (nrow(actions)) {
      paste0(
        "| ", actions$card, " | ", actions$leg, " | ", state, " | ", verdict,
        " | ", issue, " |"
      )
    }
  )
}

cards_main <- function(args) {
  command <- args[[1L]]
  opts <- args[-1L]
  option <- function(name, default = NULL) {
    hit <- grep(paste0("^--", name, "="), opts, value = TRUE)
    if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
  }
  need <- function(name) {
    value <- option(name)
    if (is.null(value)) {
      stop("missing --", name, "=", call. = FALSE)
    }
    value
  }
  if (command == "plans") {
    cards_plans(need("bmm-dir"), need("leg"), need("bmm-ref"), need("out"))
  } else if (command == "stale") {
    cards <- option("only-cards", "")
    cards_stale(
      need("plans"), need("cards-dir"), need("description"), need("out"),
      only_cards = setdiff(trimws(strsplit(cards, "[, ]+")[[1L]]), ""),
      only_leg = option("only-leg", "")
    )
  } else if (command == "issues") {
    cards_issues(
      need("plans"), need("stale"), need("cards-dir"), need("out-dir"),
      existing = option("existing"), dry_run = "--dry-run" %in% opts
    )
  } else {
    stop("unknown command '", command, "'.", call. = FALSE)
  }
  invisible(NULL)
}

if (sys.nframe() == 0L) {
  cards_main(commandArgs(trailingOnly = TRUE))
}
