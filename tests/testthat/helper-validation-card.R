# The typed-number check of render_card(): every number a rendered card prints
# must come from the result it was rendered from

card_html <- function(file) {
  paste(readLines(file, warn = FALSE), collapse = "\n")
}

# The text a reader sees of a card, or of a piece of its HTML: no head, scripts,
# styles or tags. A <wbr> only marks where a long name may break.
card_visible_text <- function(file, html = card_html(file)) {
  html <- gsub("(?s)<head>.*?</head>", " ", html, perl = TRUE)
  html <- gsub("(?s)<script.*?</script>", " ", html, perl = TRUE)
  html <- gsub("(?s)<style.*?</style>", " ", html, perl = TRUE)
  html <- gsub("<wbr>", "", html, fixed = TRUE)
  html <- gsub("<[^>]+>", " ", html)
  entities <- c(
    "&gt;" = ">", "&lt;" = "<", "&quot;" = "\"", "&#39;" = "'", "&amp;" = "&"
  )
  for (entity in names(entities)) {
    html <- gsub(entity, entities[[entity]], html, fixed = TRUE)
  }
  html <- gsub("&(#[0-9]+|#x[0-9a-fA-F]+|[a-zA-Z]+);", " ", html)
  # Pandoc's smart quotes
  html <- gsub("\u2018|\u2019", "'", html)
  gsub("[[:space:]]+", " ", html)
}

# The HTML and the text of one part of a card: of a check's fold by its stage,
# of a panel of results or a fold of the run by its title
card_part <- function(file, name) {
  html <- card_html(file)
  starts <- gregexpr(
    "<details class=\"check|<section class=\"panel|<h2|<h3 class=\"group", html
  )[[1L]]
  parts <- substring(html, starts, c(starts[-1L] - 1L, nchar(html)))
  text <- trimws(vapply(parts, function(part) {
    card_visible_text(html = part)
  }, character(1), USE.NAMES = FALSE))
  # a check's question can be the title of a panel as well
  check <- grepl("id=\"check-", parts, fixed = TRUE)
  at <- grepl(paste0("id=\"check-", name, "\""), parts, fixed = TRUE) |
    (!check & startsWith(text, name))
  if (sum(at) != 1L) {
    stop(sum(at), " parts of the card are named '", name, "'", call. = FALSE)
  }
  list(html = parts[at], text = text[at])
}

# The rows of the first table in a piece of a card's HTML, its head first, each
# the text of its cells
card_table_rows <- function(html) {
  find <- function(text, element) {
    pattern <- sprintf("(?s)<%1$s[ >].*?</%1$s>", element)
    regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1L]]
  }
  lapply(find(find(html, "table")[[1L]], "tr"), function(row) {
    trimws(vapply(find(row, "t[hd]"), function(cell) {
      card_visible_text(html = cell)
    }, character(1), USE.NAMES = FALSE))
  })
}

# What the card's script draws from, as the page holds it
card_data <- function(file) {
  html <- card_html(file)
  data <- sub(".*<script[^>]*id=\"card-data\"[^>]*>", "", html)
  data <- sub("</script>.*", "", data)
  # "</script" would end the element, and "<!--<script" would keep it open
  testthat::expect_no_match(data, "<", fixed = TRUE)
  jsonlite::fromJSON(data, simplifyVector = FALSE)
}

# The numbers in a text, leaving out those inside names, versions, issue
# references and decision numbers
card_number_tokens <- function(text) {
  pattern <- "(?<![\\w.#-])-?[0-9]+(?:\\.[0-9]+)?(?:[eE][-+]?[0-9]+)?(?![\\w.])"
  unlist(regmatches(text, gregexpr(pattern, text, perl = TRUE)))
}

# Whether a printed token is one of `values` rounded to its precision
card_token_explained <- function(token, values) {
  values <- values[is.finite(values)]
  if (length(values) == 0L) {
    return(FALSE)
  }
  t <- as.numeric(token)
  parts <- strsplit(tolower(token), "e", fixed = TRUE)[[1L]]
  decimals <- if (grepl(".", parts[[1L]], fixed = TRUE)) {
    nchar(sub("^[^.]*\\.", "", parts[[1L]]))
  } else {
    0L
  }
  exponent <- if (length(parts) > 1L) as.numeric(parts[[2L]]) else 0
  # an integer's trailing zeros may be rounding: 22000 is 21987 to three
  # significant digits
  if (decimals == 0L && exponent == 0 && t != 0) {
    digits <- sub("^-", "", parts[[1L]])
    exponent <- nchar(digits) - nchar(sub("0+$", "", digits))
  }
  tol <- 0.5 * 10^(exponent - decimals) * (1 + 1e-9)
  any(abs(values - t) <= tol)
}

# The numeric values of a list, recursively
card_numeric_values <- function(x) {
  if (is.data.frame(x)) x <- as.list(x)
  if (is.list(x)) {
    return(unlist(lapply(x, card_numeric_values), use.names = FALSE))
  }
  if (is.numeric(x) || is.logical(x)) as.double(x) else numeric()
}

# The strings of a list, recursively, with dates and times formatted
card_strings <- function(x) {
  if (inherits(x, c("POSIXt", "Date"))) {
    # the card prints its times in UTC
    return(format(x, tz = "UTC"))
  }
  if (is.data.frame(x)) x <- as.list(x)
  if (is.list(x)) {
    return(unlist(lapply(x, card_strings), use.names = FALSE))
  }
  if (is.character(x) || is.factor(x)) as.character(x) else character()
}

# The text without the phrases of `pattern`. A phrase stands or falls as a
# whole: where `explained()`, which gets its numbers as tokens, does not find
# them together in the result, the phrase joins the attribute `unexplained`.
card_without <- function(text, pattern, explained) {
  at <- gregexpr(pattern, text, perl = TRUE)
  phrases <- unique(regmatches(text, at)[[1L]])
  ok <- vapply(phrases, function(phrase) {
    isTRUE(explained(card_number_tokens(phrase)))
  }, logical(1))
  unexplained <- c(attr(text, "unexplained"), phrases[!ok])
  regmatches(text, at) <- lapply(regmatches(text, at), gsub,
    pattern = ".+", replacement = " "
  )
  structure(text, unexplained = unexplained)
}

# The card's text without its intervals, counts of intervals and of rows, and
# shares in percent, as far as the recovery, the numbers and the criteria of the
# result explain them
card_text_to_explain <- function(text, result) {
  numbers <- as.data.frame(result$numbers)
  grid <- paste(result$plan$grid$n_subjects, "x", result$plan$grid$n_trials)
  numbers <- numbers[numbers$condition %in% grid, , drop = FALSE]
  rows <- vapply(split(numbers, numbers$stage), function(x) {
    nrow(unique(x[c("condition", "level", "term")]))
  }, integer(1))
  if (!is.null(result$recovery)) {
    fits <- as.data.frame(result$recovery)
    fits <- fits[fits$level %in% c("population", "sd"), , drop = FALSE]
    rows <- c(rows, nrow(unique(fits[c("level", "condition", "replication")])))
    rounds <- function(token, values) {
      vapply(values, card_token_explained, logical(1), token = token)
    }
    text <- card_without(
      text, "[-0-9.e]+ \\([-0-9.e]+ to [-0-9.e]+\\)", function(tokens) {
        near <- fits[rounds(tokens[[1L]], fits$estimate), , drop = FALSE]
        any(
          rounds(tokens[[2L]], near$ci_low) & rounds(tokens[[3L]], near$ci_high)
        )
      }
    )
    text <- card_without(
      text, "true value [-0-9.e]+, contained in [0-9]+ of [0-9]+ intervals",
      function(tokens) {
        any(vapply(split(fits, paste(fits$level, fits$term)), function(x) {
          card_token_explained(tokens[[1L]], x$true_value) &&
            sum(x$covered, na.rm = TRUE) == as.numeric(tokens[[2L]]) &&
            sum(!is.na(x$covered)) == as.numeric(tokens[[3L]])
        }, logical(1)))
      }
    )
    level <- attr(result$recovery, "ci_level")
    text <- card_without(
      text, "About [0-9.]+ of 100 intervals",
      function(tokens) as.numeric(tokens[[1L]]) == 100 * level
    )
  }
  text <- card_without(
    text, "\\([0-9]+ rows?\\)", function(tokens) as.numeric(tokens) %in% rows
  )
  shares <- c(
    result$verdicts$value,
    numbers$value[numbers$metric %in% c("power", "false_positive_rate")],
    card_numeric_values(result$plan$criteria)
  )
  card_without(
    text, "(?<![-0-9.])[0-9.]+%",
    function(tokens) card_token_explained(tokens, 100 * shares)
  )
}

# The numbers on a rendered card that the result does not explain. A number is
# explained when it rounds a stored value or appears in a string the result
# stores, and a phrase of card_text_to_explain() by its own source; with a
# benchmark record, that record's numbers explain the Performance section.
card_unexplained_numbers <- function(file, result, benchmark = NULL) {
  plan <- result$plan
  changes <- result$changes
  cells <- attr(result$recovery, "cells")
  first <- result$verdicts[!duplicated(result$verdicts$stage), ]
  ran <- first$status == "ok"
  gates <- if ("gates" %in% names(first)) first$gates else first$required
  behind <- first$stage %in% result$headline$stages
  bench_times <- c(
    "us_per_gradient_median", "us_per_gradient_warmup_median"
  )
  values <- c(
    if (!is.null(benchmark)) {
      c(
        card_numeric_values(benchmark[c("design", "rows", "summary")]),
        card_numeric_values(benchmark$summary[bench_times]) / 1000,
        card_numeric_values(benchmark$machine)
      )
    },
    card_numeric_values(result$numbers[c("value", "mcse")]),
    card_numeric_values(result$verdicts["value"]),
    card_numeric_values(result$stages[c("seconds", "issue")]),
    card_numeric_values(result$compared_cell),
    # the simulated data sets: how many, their places in a design, and the
    # values they were simulated with, on the scale of the estimates
    if (!is.null(cells)) nrow(unique(cells[c("condition", "replication")])),
    unique(result$recovery$replication),
    unique(result$recovery$true_value[result$recovery$level != "subject"]),
    # how many checks count, are reported, withhold the verdict or have no
    # result, and how many variables the calibration ranked
    table(paste(ran, gates)), table(paste(ran, behind)),
    sum(result$numbers$metric == "outside_band"),
    nrow(plan$grid),
    # the lowest median r of each label, as the help of card_guidance() gives it
    0.7, 0.8, 0.9,
    card_numeric_values(result$run_info),
    card_numeric_values(plan[c(
      "pars", "sds", "cors", "grid", "reps", "seed", "seeds", "sampler",
      "sbc", "prior_check", "criteria"
    )]),
    if (!is.null(changes)) {
      c(
        card_numeric_values(
          changes[c("old", "new", "diff", "mcse_old", "mcse_new")]
        ),
        attr(changes, "n_compared"), sum(changes$moved, na.rm = TRUE)
      )
    }
  )
  strings <- c(
    if (!is.null(benchmark)) {
      c(
        card_strings(benchmark$summary["implementation"]),
        card_strings(benchmark$machine[c(
          "cpu_model", "cmdstan_version", "unpublishable_reason"
        )]),
        format(benchmark$machine$timestamp, "%Y-%m-%d", tz = "UTC")
      )
    },
    card_strings(result$run_info),
    card_strings(plan[c(
      "model_name", "defaults", "owner", "version", "hash",
      "bmmtools_version", "sections"
    )]),
    card_strings(plan$model[c("name", "citation")]),
    plan$sbc$prior_reason, plan$prior_check$range_reason,
    plan[["reference_trials_reason"]],
    # the reference the agreement stage compared, printed as stored but for
    # its local paths
    card_strings(plan[["reference"]][c(
      "source", "package", "version", "call", "date"
    )]),
    # the calibration's rule, printed as its code, and why it is there
    plan$sbc[["accept_reason"]],
    attr(result$sbc, "bmmtools_sbc")$accept$rule,
    # the prior rows the card prints: "normal(0, 2)" types 0 and 2
    card_strings(plan$sbc$prior),
    card_strings(result$stages[c("title", "status", "reason", "message")]),
    card_strings(result$verdicts[intersect(
      c("title", "criterion", "note", "label", "needed", "shown"),
      names(result$verdicts)
    )]),
    result$headline$text,
    result$judged_by,
    result$run_headline$text,
    card_strings(result$numbers[c("condition", "level", "term", "metric")]),
    if (!is.null(changes)) {
      c(attr(changes, "old_bmm"), attr(changes, "new_bmm"))
    }
  )
  known <- card_number_tokens(paste(strings, collapse = " "))
  text <- card_text_to_explain(card_visible_text(file), result)
  tokens <- unique(card_number_tokens(text))
  tokens <- setdiff(tokens, known)
  explained <- vapply(tokens, card_token_explained, logical(1), values)
  c(attr(text, "unexplained"), tokens[!explained])
}

# The prose of a Quarto template: no code chunks, no inline code, no
# front-matter fences, no blank lines
card_template_prose <- function(file) {
  lines <- readLines(file, warn = FALSE)
  fence <- grepl("^```", lines)
  inside <- (cumsum(fence) %% 2L == 1L) | fence
  lines <- lines[!inside]
  lines <- gsub("`r [^`]*`", "", lines)
  lines[nzchar(trimws(lines)) & lines != "---"]
}

# A reference implementation's estimates with its provenance, as a plan takes
# it
summary_reference <- function() {
  tibble::tibble(
    term = c("kappa", "thetat"), estimate = c(0.1, -0.1),
    package = "mixtur", version = "1.2.3", call = "mixtur::fit_mixtur()",
    data_hash = "abc", date = "2026-10-24", source = "mixtur"
  )
}

# What render_card() hands the template: the copy of the result, with its
# `card`. Quarto is replaced by a function that reads it and writes an empty
# card, so this needs the quarto package for the binding, not the CLI.
card_given <- function(result, ...) {
  given <- NULL
  testthat::local_mocked_bindings(
    quarto_cli_path = function() "quarto", .package = "bmmtools"
  )
  testthat::local_mocked_bindings(
    quarto_render = function(input, execute_params, ...) {
      given <<- readRDS(execute_params$result)
      file.create(file.path(dirname(input), "card.html"))
    },
    .package = "quarto"
  )
  render_card(result, withr::local_tempfile(fileext = ".html"), ...)
  given
}
