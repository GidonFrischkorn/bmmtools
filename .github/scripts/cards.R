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

# The rule write_card_summary() applies to a card name
valid_card_name <- function(x) grepl("^[a-z][a-z0-9_]*$", x)

# The fields of the plan tables are text from a job that ran code from another
# repository, so each one is untrusted here. A rule is true for a good value.
plan_rules <- list(
  card = valid_card_name,
  leg = function(x) x %in% names(card_legs),
  bmm_version = function(x) !is.na(x),
  bmm_ref = function(x) grepl("^[0-9a-f]{40}$", x),
  sources = function(x) x %in% c("TRUE", "FALSE"),
  plan_hash = function(x) !is.na(x),
  seed = function(x) !is.na(x),
  help_page = function(x) x == "" | grepl("^[A-Za-z0-9._]+$", x)
)

stale_states <- c("current", "stale", "missing", "does not source")
stale_reason_names <- c(
  "plan hash", "plan seed", "bmm version", "bmm commit", "bmmtools release",
  "summary file unreadable"
)

stale_rules <- list(
  card = valid_card_name,
  leg = function(x) x %in% names(card_legs),
  state = function(x) x %in% stale_states,
  reasons = function(x) {
    vapply(strsplit(x, "; ", fixed = TRUE), function(r) {
      all(r %in% stale_reason_names)
    }, logical(1))
  }
)

# For each row, the names of the fields whose rule fails ("" when none); a
# column the table lacks fails for every row
failed_fields <- function(table, rules) {
  failed <- rep("", nrow(table))
  for (field in names(rules)) {
    ok <- if (field %in% names(table)) {
      rules[[field]](table[[field]])
    } else {
      rep(FALSE, nrow(table))
    }
    ok[is.na(ok)] <- FALSE
    old <- failed[!ok]
    failed[!ok] <- ifelse(nzchar(old), paste0(old, ", ", field), field)
  }
  failed
}

# The rows of the tables in `files` that pass every rule, and the rejected
# ones as table number, row number and the names of the failed fields. A pair
# of card and leg that occurs twice is rejected from its second row on.
read_checked <- function(files, rules) {
  kept <- list()
  rejected <- list()
  rejection <- function(table, row, fields) {
    data.frame(
      table = table, row = row, fields = fields, stringsAsFactors = FALSE
    )
  }
  for (j in seq_along(files)) {
    table <- tryCatch(
      utils::read.csv(files[[j]],
        colClasses = "character", na.strings = character()
      ),
      error = function(e) NULL
    )
    if (is.null(table)) {
      rejected <- c(
        rejected, list(rejection(j, NA_integer_, "unreadable table"))
      )
      next
    }
    failed <- failed_fields(table, rules)
    if (any(nzchar(failed))) {
      rejected <- c(rejected, list(
        rejection(j, which(nzchar(failed)), failed[nzchar(failed)])
      ))
    }
    good <- table[!nzchar(failed), names(rules), drop = FALSE]
    good$table <- rep(j, nrow(good))
    good$row <- which(!nzchar(failed))
    kept[[length(kept) + 1L]] <- good
  }
  rows <- do.call(rbind, kept)
  if (is.null(rows)) {
    rows <- data.frame(
      stats::setNames(rep(list(character()), length(rules)), names(rules)),
      table = integer(), row = integer(), stringsAsFactors = FALSE
    )
  }
  twice <- duplicated(rows[c("card", "leg")])
  if (any(twice)) {
    rejected <- c(rejected, list(rejection(
      rows$table[twice], rows$row[twice], "card and leg occur twice"
    )))
    rows <- rows[!twice, , drop = FALSE]
  }
  list(
    rows = rows,
    rejected = do.call(rbind, rejected) %||%
      data.frame(table = integer(), row = integer(), fields = character())
  )
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# The checked plan tables of a folder, the plan files' legs that have a table
# (the table's name says which leg it is) and what was rejected
read_plans <- function(dir) {
  files <- sort(list.files(dir, "\\.csv$", full.names = TRUE))
  legs <- sub("^plans-(.*)\\.csv$", "\\1", basename(files))
  c(
    read_checked(files, plan_rules),
    list(n_tables = length(files), legs = intersect(legs, names(card_legs)))
  )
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

# True when both versions parse with at least three numeric components and
# agree in the first three. The fourth component is ignored: the development
# version is bumped right after a release, and a card run on the release would
# otherwise go stale without a release having happened. A value that is
# missing or does not parse cannot be shown to be the same release.
same_release <- function(a, b) {
  release <- function(x) {
    if (is.null(x) || length(x) != 1L || is.na(x)) {
      return(NULL)
    }
    parts <- regmatches(
      x, regexec("^([0-9]+)[.-]([0-9]+)[.-]([0-9]+)([.-][0-9]+)*$", x)
    )[[1L]]
    if (length(parts)) as.numeric(parts[2:4])
  }
  a <- release(a)
  b <- release(b)
  !is.null(a) && !is.null(b) && identical(a, b)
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
      !same_release(bmmtools_version, json_text(summary$bmmtools_version))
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
  if (plans$n_tables == 0L) {
    stop(
      "no plan table (.csv) in '", plans_dir, "': the plans job of no leg ",
      "produced one.",
      call. = FALSE
    )
  }
  plans <- plans$rows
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
      stringsAsFactors = FALSE
    )
  })
  table <- do.call(rbind, rows)
  if (is.null(table)) {
    table <- data.frame(
      card = character(), leg = character(), state = character(),
      reasons = character()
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
red_body <- function(summary, row, plan_row, marker) {
  headline <- summary$headline
  lines <- c(
    paste0("**", json_text(headline$state), "**: ", json_text(headline$text)),
    ""
  )
  if (row$state == "stale") {
    lines <- c(lines, paste0(
      "This card is stale (", row$reasons, "): the published summary ",
      "describes an older plan or build than the one read now."
    ), "")
  }
  rests_on <- vapply(headline$stages, json_text, character(1))
  failed <- list()
  not_ok <- list()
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
    status <- json_text(stage$status)
    # a headline of "incomplete" rests on a required stage that is not ok,
    # whatever status the stage has
    rests <- json_text(stage$stage) %in% rests_on ||
      status %in% c("failed", "skipped")
    if (rests && !identical(status, "ok")) {
      reason <- json_text(stage$reason)
      not_ok[[length(not_ok) + 1L]] <- paste0(
        "- ", stage$title, " (", status, ")",
        if (!is.na(reason)) paste0(": ", reason)
      )
    }
  }
  if (length(failed)) {
    lines <- c(lines, "Criteria not met:", "", unlist(failed), "")
  }
  if (length(not_ok)) {
    lines <- c(
      lines, "Stages the headline rests on that are not ok:", "",
      unlist(not_ok), ""
    )
  }
  ref <- json_text(summary$bmm_ref)
  if (!is.na(ref) && !grepl("^[0-9a-f]{40}$", ref)) {
    ref <- NA_character_
  }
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
  c(
    lines,
    paste0(
      "- summary: ", card_site, "/cards/",
      if (row$leg == "develop") "develop/", row$card, ".json"
    ),
    "",
    marker
  )
}

green_comment <- function(summary, marker) {
  ref <- json_text(summary$bmm_ref)
  if (!is.na(ref) && !grepl("^[0-9a-f]{40}$", ref)) {
    ref <- NA_character_
  }
  c(
    paste0(
      "green at bmm ", json_text(summary$bmm_version),
      if (!is.na(ref)) paste0(" ", ref)
    ),
    "",
    marker
  )
}

# Names the run a summary describes, per card and leg and for red or green, so
# that one run is reported once. It is built from what belongs to the run (the
# plan's hash, the bmm build and the time the run started), not from
# `generated`, which changes when the same run is written again. Characters
# that could end an HTML comment or inject markup are replaced.
run_marker <- function(card, leg, kind, summary) {
  start <- NA_character_
  for (record in summary$run_record) {
    if (identical(record$when, "start")) {
      start <- json_text(record$timestamp)
      break
    }
  }
  field <- function(x) {
    gsub("[^A-Za-z0-9._+:]", "_", if (is.na(x)) "none" else x)
  }
  paste0(
    "<!-- bmmtools-card ", card, " ", leg, " ", kind,
    " plan=", field(json_text(summary$plan$hash)),
    " bmm=", field(json_text(summary$bmm_version)),
    " ref=", field(json_text(summary$bmm_ref)),
    " start=", field(start), " -->"
  )
}

# The issues carrying the label, as a list of number, title, state, body and,
# when the input has them, the text of each comment
read_existing <- function(path) {
  lapply(jsonlite::read_json(path, simplifyVector = FALSE), function(i) {
    list(
      number = as.integer(i$number),
      title = as.character(i$title),
      state = toupper(as.character(i$state)),
      body = as.character(i$body %||% ""),
      comments = if (!is.null(i$comments)) {
        vapply(
          i$comments, function(comment) as.character(comment$body %||% ""),
          character(1)
        )
      }
    )
  })
}

# True when the issue's body or one of its comments carries the marker. The
# comments are read only when the body does not carry it.
reported <- function(issue, marker, fetch_comments) {
  if (grepl(marker, issue$body, fixed = TRUE)) {
    return(TRUE)
  }
  comments <- issue$comments %||% fetch_comments(issue$number)
  any(grepl(marker, comments, fixed = TRUE))
}

# What to do for one card and leg whose summary is red or green, given the
# issues of that exact title: act once per run. A closed red issue that carries
# this run's marker was closed by a person for this run, so it stays closed.
decide_action <- function(kind, title, marker, issues, fetch_comments) {
  same <- Filter(function(i) identical(i$title, title), issues)
  same <- same[order(vapply(same, function(i) i$number, integer(1)),
    decreasing = TRUE
  )]
  open <- Filter(function(i) identical(i$state, "OPEN"), same)
  closed <- Filter(function(i) identical(i$state, "CLOSED"), same)
  none <- function(note, number = NA_integer_) {
    list(action = "none", number = number, note = note)
  }
  if (kind == "red") {
    if (length(open)) {
      number <- open[[1L]]$number
      if (reported(open[[1L]], marker, fetch_comments)) {
        return(none("already reported", number))
      }
      return(list(action = "comment", number = number, note = ""))
    }
    if (length(closed) && reported(closed[[1L]], marker, fetch_comments)) {
      return(none("closed for this run", closed[[1L]]$number))
    }
    return(list(action = "open", number = NA_integer_, note = ""))
  }
  if (!length(open)) {
    return(none("no open issue"))
  }
  number <- open[[1L]]$number
  if (reported(open[[1L]], marker, fetch_comments)) {
    return(none("already reported", number))
  }
  list(action = "comment green", number = number, note = "")
}

# gh is run through system2(), which starts a shell; what keeps the arguments
# (a title, a path) from being read as shell syntax is that every one is quoted
run_gh <- function(args, stdout = "") {
  status <- system2("gh", shQuote(args), stdout = stdout)
  if (!identical(status, 0L)) {
    stop("gh ", args[[1L]], " ", args[[2L]], " failed (exit ", status, ").",
      call. = FALSE
    )
  }
  invisible(status)
}

# One read of the labelled issues (all states, with their bodies) and one read
# of the comments of each issue whose body does not already settle the question
live_comments <- function(number) {
  file <- tempfile(fileext = ".json")
  run_gh(c("issue", "view", as.character(number), "--json", "comments"),
    stdout = file
  )
  comments <- jsonlite::read_json(file, simplifyVector = FALSE)$comments
  vapply(
    comments, function(comment) as.character(comment$body %||% ""),
    character(1)
  )
}

# Rejected rows by their position and the name of the failed field, never by
# their content
describe_rejected <- function(rejected, source) {
  if (!nrow(rejected)) {
    return(character())
  }
  paste0(
    source, " table ", rejected$table,
    ifelse(is.na(rejected$row), "", paste0(" row ", rejected$row)), ": ",
    rejected$fields
  )
}

# Decides per card and leg what is red, writes what each issue would say and,
# unless `dry_run`, opens or comments it with gh. Returns the table of actions.
cards_issues <- function(plans_dir, stale_file, cards_dir, out_dir,
                         existing = NULL, dry_run = FALSE,
                         only_cards = character()) {
  plans <- read_plans(plans_dir)
  stale <- read_checked(stale_file, stale_rules)
  known <- paste(plans$rows$card, plans$rows$leg)
  unmatched <- !paste(stale$rows$card, stale$rows$leg) %in% known
  if (any(unmatched)) {
    stale$rejected <- rbind(stale$rejected, data.frame(
      table = stale$rows$table[unmatched], row = stale$rows$row[unmatched],
      fields = "card and leg have no plan row"
    ))
    stale$rows <- stale$rows[!unmatched, , drop = FALSE]
  }
  stale_rows <- stale$rows
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  fetch_comments <- function(number) character()
  if (dry_run) {
    issues <- if (!is.null(existing)) read_existing(existing) else list()
  } else {
    listed <- file.path(out_dir, "existing-issues.json")
    run_gh(c(
      "issue", "list", "--label", card_label, "--state", "all",
      "--limit", "500", "--json", "number,title,state,body"
    ), stdout = listed)
    issues <- read_existing(listed)
    fetch_comments <- live_comments
  }

  actions <- lapply(seq_len(nrow(stale_rows)), function(i) {
    row <- stale_rows[i, , drop = FALSE]
    at <- plans$rows$card == row$card & plans$rows$leg == row$leg
    plan_row <- plans$rows[at, , drop = FALSE][1L, ]
    path <- summary_path(cards_dir, row$card, row$leg)
    summary <- if (row$state %in% c("current", "stale") && file.exists(path)) {
      read_summary(path)
    }
    kind <- if (is.null(summary)) {
      ""
    } else {
      headline_kind(json_text(summary$headline$state))
    }
    title <- NA_character_
    decision <- list(action = "none", number = NA_integer_, note = "")
    body <- ""
    if (kind %in% c("red", "green")) {
      title <- issue_title(
        row$card, row$leg, json_text(summary$bmm_version)
      )
      marker <- run_marker(row$card, row$leg, kind, summary)
      decision <- decide_action(kind, title, marker, issues, fetch_comments)
      if (decision$action != "none") {
        body <- file.path(out_dir, paste0(row$card, "-", row$leg, ".md"))
        writeLines(
          if (kind == "red") {
            red_body(summary, row, plan_row, marker)
          } else {
            green_comment(summary, marker)
          },
          body
        )
      }
    }
    data.frame(
      card = row$card, leg = row$leg, state = row$state,
      reasons = row$reasons, headline = kind, action = decision$action,
      note = decision$note, title = title, number = decision$number,
      body = body, stringsAsFactors = FALSE
    )
  })
  actions <- do.call(rbind, actions)
  if (is.null(actions)) {
    actions <- data.frame(
      card = character(), leg = character(), state = character(),
      reasons = character(), headline = character(), action = character(),
      note = character(), title = character(), number = integer(),
      body = character()
    )
  }
  utils::write.csv(actions, file.path(out_dir, "actions.csv"),
    row.names = FALSE
  )

  valid <- only_cards[valid_card_name(only_cards)]
  notes <- c(
    if (length(setdiff(names(card_legs), plans$legs))) {
      paste0(
        "No plan table for leg ",
        paste(setdiff(names(card_legs), plans$legs), collapse = " and "),
        ": its plans job produced none."
      )
    },
    if (nrow(plans$rejected) + nrow(stale$rejected)) {
      listed <- c(
        describe_rejected(plans$rejected, "plan"),
        describe_rejected(stale$rejected, "stale")
      )
      paste0(
        "Rejected rows: ", length(listed), " (",
        paste(utils::head(listed, 20L), collapse = "; "),
        if (length(listed) > 20L) {
          paste0("; and ", length(listed) - 20L, " more")
        },
        ")."
      )
    },
    if (length(setdiff(valid, stale_rows$card))) {
      paste0(
        "No row for the requested card: ",
        paste(setdiff(valid, stale_rows$card), collapse = ", "), "."
      )
    },
    if (length(only_cards) > length(valid)) {
      paste0(
        length(only_cards) - length(valid),
        " requested name(s) are not valid card names."
      )
    }
  )
  summary_lines <- run_summary(actions, notes)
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

# The run summary: the counts, one line per card and leg, then the notes
run_summary <- function(actions, notes = character()) {
  state <- ifelse(actions$state == "stale",
    paste0("stale (", actions$reasons, ")"), actions$state
  )
  verdict <- ifelse(nzchar(actions$headline), actions$headline, "-")
  issue <- ifelse(actions$action == "none", "-", actions$action)
  issue <- ifelse(nzchar(actions$note) & actions$action == "none",
    paste0("- (", actions$note, ")"), issue
  )
  c(
    "## Validation cards",
    "",
    paste0(
      "- current: ", sum(actions$state == "current"),
      ", stale: ", sum(actions$state == "stale"),
      ", missing: ", sum(actions$state == "missing"),
      ", does not source: ", sum(actions$state == "does not source"),
      ", red: ", sum(actions$headline == "red")
    ),
    "",
    "| card | leg | state | headline | issue |",
    "|---|---|---|---|---|",
    if (nrow(actions)) {
      paste0(
        "| ", actions$card, " | ", actions$leg, " | ", state, " | ", verdict,
        " | ", issue, " |"
      )
    },
    if (length(notes)) c("", paste0("- ", notes))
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
      existing = option("existing"), dry_run = "--dry-run" %in% opts,
      only_cards = setdiff(
        trimws(strsplit(option("only-cards", ""), "[, ]+")[[1L]]), ""
      )
    )
  } else {
    stop("unknown command '", command, "'.", call. = FALSE)
  }
  invisible(NULL)
}

if (sys.nframe() == 0L) {
  cards_main(commandArgs(trailingOnly = TRUE))
}
