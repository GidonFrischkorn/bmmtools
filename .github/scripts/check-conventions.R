# Conventions check for the source tree (AGENTS.md). Base R only.
#
#   Rscript .github/scripts/check-conventions.R             # check, exit 1 on a breach
#   Rscript .github/scripts/check-conventions.R --list=RULE # print the lines a rule counts
#   Rscript .github/scripts/check-conventions.R --advisory  # also list one-caller helpers
#
# Run from the package root, or pass the root as the first argument.
#
# A ratchet is a count that existing code is allowed and new code is not: its
# pin in conventions-pins.txt may only be lowered. A count above its pin fails;
# a count below it asks for the pin to be lowered. The zero rules have no pin.
#
# This is a script and not a test because R CMD check tests the built package,
# which has no R/ source, no man/ and no .github/ to read.

args <- commandArgs(trailingOnly = TRUE)
flags <- args[startsWith(args, "--")]
root <- sub("/+$", "", c(args[!startsWith(args, "--")], ".")[1])
list_rule <- sub("^--list=", "", grep("^--list=", flags, value = TRUE))
advisory <- "--advisory" %in% flags
unknown <- setdiff(flags, c("--advisory", grep("^--list=", flags, value = TRUE)))
if (length(unknown) || length(list_rule) > 1) {
  stop("usage: check-conventions.R [root] [--list=RULE] [--advisory]", call. = FALSE)
}
if (!file.exists(file.path(root, "DESCRIPTION"))) {
  stop("no DESCRIPTION in '", root, "': run from the package root", call. = FALSE)
}

files_in <- function(dir, pattern) {
  sort(list.files(file.path(root, dir), pattern = pattern, recursive = TRUE, full.names = TRUE),
       method = "radix")
}
places <- list(
  R = files_in("R", "\\.R$"),
  tests = files_in("tests", "\\.R$"),
  man = files_in("man", "\\.Rd$"),
  # what a reader of the website, the README or a rendered card sees, and the
  # scripts whose code the articles show
  docs = c(file.path(root, "README.Rmd"), files_in("vignettes", "\\.(Rmd|qmd|R)$"),
           files_in("inst", "\\.(Rmd|qmd|R|sh)$"))
)
places$docs <- places$docs[file.exists(places$docs)]
rel <- function(f) substring(f, nchar(root) + 2L)

# Lines are matched as bytes, so a count does not depend on the locale.
read_lines <- function(f) {
  x <- readLines(f, warn = FALSE)
  data.frame(file = rep(rel(f), length(x)), line = seq_along(x), text = x)
}
lines_of <- lapply(places, function(fs) do.call(rbind, lapply(fs, read_lines)))

# Tokens of the R sources, for the rules that must tell code, strings and
# comments apart.
tokens <- function(files) {
  do.call(rbind, lapply(files, function(f) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE), includeText = NA)
    pd <- pd[pd$terminal, c("line1", "token", "text")]
    data.frame(file = rep(rel(f), nrow(pd)), line = pd$line1, token = pd$token, text = pd$text)
  }))
}
tok <- list(R = tokens(places$R), tests = tokens(places$tests))
# the source lines of the tokens `keep` selects
at <- function(place, keep) {
  d <- lines_of[[place]]
  hit <- unique(tok[[place]][keep, c("file", "line")])
  d[paste(d$file, d$line) %in% paste(hit$file, hit$line), ]
}

# Rule 8: development provenance.
patterns <- c(
  milestone = "[Mm]ilestone",
  decision = "\\bD[0-9]{2,3}\\b|[Dd]ecision [0-9]+",
  date = "\\b20[2-9][0-9]-[0-9]{2}-[0-9]{2}\\b",
  # material that is not in the repository; the last alternative is the
  # section sign, which only the design record's cross-references use
  pointer = "(?<![/\\w])local/|ARCHITECTURE|STATE-|\\bspec [0-9]+|\\xC2\\xA7",
  # an issue number, outside a link to it (a quote before the # is a colour)
  issue = "(?<![\"'&\\w])#[0-9]{1,3}\\b"
)
issue_link <- paste0(
  "\\[[^\\]]*\\]\\([^)]*/(issues|pull)/[0-9]+[^)]*\\)",
  "|\\\\href\\{[^}]*/(issues|pull)/[0-9]+[^}]*\\}\\{[^}]*\\}"
)

matches <- function(pattern_name, place) {
  # a date in code is data (a time stamp in a test); in a comment it dates a
  # measurement or a decision
  if (pattern_name == "date" && place %in% names(tok)) {
    t <- tok[[place]]
    return(at(place, t$token == "COMMENT" &
                grepl(patterns[["date"]], t$text, perl = TRUE, useBytes = TRUE)))
  }
  d <- lines_of[[place]]
  text <- d$text
  if (pattern_name == "issue") text <- gsub(issue_link, "", text, perl = TRUE, useBytes = TRUE)
  d[grepl(patterns[[pattern_name]], text, perl = TRUE, useBytes = TRUE), ]
}

found <- list()
for (place in names(places)) {
  for (p in names(patterns)) found[[paste(p, place, sep = ".")]] <- matches(p, place)
}

# Rule 9: roxygen on internal functions.
found$noRd <- lines_of$R[grepl("^\\s*#'\\s*@noRd\\b", lines_of$R$text, perl = TRUE, useBytes = TRUE), ]

# The PDF manual is typeset with LaTeX, which stops at a character it has no
# definition for. These code points are known to print. Others may print too,
# and one that does is added here when a help page needs it.
latin_a_missing <- c(
  0x126, 0x127, 0x138, 0x13F, 0x140, 0x149, 0x166, 0x167, 0x17F
)
printable <- c(
  0x9, 0x20:0x7E, 0xA0:0xFF, setdiff(0x100:0x17E, latin_a_missing),
  0x2010:0x2016, 0x2018:0x201A, 0x201C:0x201E, 0x2020:0x2022, 0x2026,
  0x2030:0x2031, 0x2039:0x203A, 0x2044, 0x20AC, 0x2122, 0x2190:0x2193
)
man <- lines_of$man
unprintable <- vapply(
  man$text, function(x) !all(utf8ToInt(x) %in% printable), logical(1)
)
found$unprintable.man <- man[unprintable, ]

tok_r <- tok$R
tok_t <- tok$tests

# Rule 4: a helper returns its result.
found$superassign <- at("R", tok_r$token == "LEFT_ASSIGN" & tok_r$text == "<<-")

# Package requirements.
found$bmm_internal <- at("R", tok_r$token == "SYMBOL_PACKAGE" & tok_r$text == "bmm" &
                           c(tok_r$token[-1] == "NS_GET_INT", FALSE))
found$set_seed <- at("R", tok_r$token %in% c("SYMBOL_FUNCTION_CALL", "SYMBOL") &
                       tok_r$text == "set.seed")

# Rule 17: the title is the first string after the call.
opens <- which(tok_t$token == "SYMBOL_FUNCTION_CALL" & tok_t$text %in% c("test_that", "describe", "it"))
strings <- which(tok_t$token == "STR_CONST")
title_at <- strings[findInterval(opens, strings) + 1L]
title_at <- title_at[!is.na(title_at)]
titles <- tok_t[title_at, c("file", "line", "text")]
found$test_title <- titles[grepl(paste(patterns[c("milestone", "decision")], collapse = "|"),
                                 titles$text, perl = TRUE, useBytes = TRUE), ]

# Rule 11: bullets of the development section of NEWS.md.
news_long <- function(max_words = 100L) {
  f <- file.path(root, "NEWS.md")
  empty <- data.frame(file = character(), line = integer(), text = character())
  if (!file.exists(f)) return(empty)
  x <- readLines(f, warn = FALSE)
  heads <- grep("^# ", x)
  if (!length(heads) || !grepl("development version", x[heads[1]], fixed = TRUE)) return(empty)
  last <- if (length(heads) > 1) heads[2] - 1L else length(x)
  idx <- seq(heads[1] + 1L, length.out = max(last - heads[1], 0L))
  idx <- idx[!grepl("^#", x[idx])]
  bullet <- cumsum(grepl("^[*-] ", x[idx]))
  idx <- idx[bullet > 0]
  bullet <- bullet[bullet > 0]
  if (!length(idx)) return(empty)
  words <- tapply(lengths(regmatches(x[idx], gregexpr("\\S+", x[idx]))), bullet, sum) - 1L
  first <- tapply(idx, bullet, min)
  over <- words > max_words
  data.frame(file = rep("NEWS.md", sum(over)), line = as.integer(first[over]),
             text = sprintf("%d words: %s", words[over], x[first[over]]))
}
found$news_dev_long <- news_long()

zero_rules <- c("bmm_internal", "set_seed", "news_dev_long", "unprintable.man")
what <- c(
  milestone = "names a milestone",
  decision = "names a decision id",
  date = "carries a date",
  pointer = "points to material outside the repository",
  issue = "carries an issue number outside a link",
  unprintable = "holds a character not known to print in the PDF manual",
  noRd = "roxygen block on an internal function (@noRd)",
  superassign = "`<<-` in R/",
  test_title = "test title names a milestone or decision",
  bmm_internal = "`bmm:::` in R/",
  set_seed = "`set.seed()` in R/",
  news_dev_long = "NEWS bullet over 100 words in the development section"
)
describe <- function(rule) {
  part <- strsplit(rule, ".", fixed = TRUE)[[1]]
  if (length(part) == 2) paste0("line in ", part[2], " ", what[[part[1]]]) else what[[rule]]
}

if (length(list_rule)) {
  if (!list_rule %in% names(found)) {
    stop("unknown rule '", list_rule, "'; rules: ", paste(names(found), collapse = ", "), call. = FALSE)
  }
  d <- found[[list_rule]]
  # a line that is not valid UTF-8 stops trimws()
  text <- iconv(d$text, "UTF-8", "UTF-8", sub = "byte")
  if (list_rule == "unprintable.man") {
    # some of these characters are invisible in the line
    hits <- vapply(d$text, function(x) {
      cp <- utf8ToInt(x)
      if (anyNA(cp)) {
        return("not UTF-8")
      }
      paste(sprintf("U+%04X", setdiff(cp, printable)), collapse = " ")
    }, "")
    text <- paste0("[", hits, "] ", text)
  }
  cat(sprintf("%s:%d: %s", d$file, d$line, trimws(text)), sep = "\n")
  quit(status = 0)
}

pin_file <- file.path(root, ".github/scripts/conventions-pins.txt")
pins_read <- utils::read.table(pin_file, col.names = c("rule", "pin"), comment.char = "#",
                               colClasses = c("character", "integer"))
ratchets <- setdiff(names(found), zero_rules)
if (!setequal(pins_read$rule, ratchets) || anyDuplicated(pins_read$rule)) {
  stop("conventions-pins.txt must name each ratchet once. Missing: ",
       paste(setdiff(ratchets, pins_read$rule), collapse = ", "), ". Not a ratchet or repeated: ",
       paste(c(setdiff(pins_read$rule, ratchets), pins_read$rule[duplicated(pins_read$rule)]),
             collapse = ", "), ".", call. = FALSE)
}
pin <- c(stats::setNames(pins_read$pin, pins_read$rule),
         stats::setNames(integer(length(zero_rules)), zero_rules))[names(found)]
count <- vapply(found, nrow, integer(1))
status <- ifelse(count > pin, "FAIL", ifelse(count < pin, "lower the pin", "ok"))

cat(sprintf("%-18s %6s %6s  %s", "rule", "count", "pin", "status"), sep = "\n")
cat(sprintf("%-18s %6d %6d  %s", names(found), count, pin, status), sep = "\n")

# Rule 4, advisory: which one-caller helpers are allowed cannot be read from
# the code, so the count is printed and never fails.
exprs <- unlist(lapply(places$R, function(f) as.list(parse(f, keep.source = FALSE))))
is_def <- vapply(exprs, function(e) {
  is.call(e) && (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("="))) &&
    is.name(e[[2]]) && is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))
}, logical(1))
defined <- vapply(exprs[is_def], function(e) as.character(e[[2]]), character(1))
ns <- readLines(file.path(root, "NAMESPACE"), warn = FALSE)
exported <- sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", ns, value = TRUE))
generics <- unique(sub("^S3method\\(([^,]+),.*", "\\1", grep("^S3method\\(", ns, value = TRUE)))
is_method <- vapply(defined, function(f) any(startsWith(f, paste0(generics, "."))), logical(1))
uses <- table(unlist(lapply(exprs, all.names)))
# the definition itself is one use of the name
n_calls <- as.integer(uses[defined]) - 1L
one_caller <- sort(defined[!defined %in% exported & !is_method & n_calls == 1L], method = "radix")
cat(sprintf(
  "\nadvisory: %d of %d internal functions have one call site in R/. Rule 4 allows that for\n", length(one_caller),
  sum(!defined %in% exported & !is_method)
), "a dispatch target, a test seam, a numerical or parsing unit and a validation stage.\n", sep = "")
if (advisory) cat(one_caller, sep = "\n")

failed <- names(found)[count > pin]
if (length(failed)) {
  cat("\nFAILED\n")
  for (rule in failed) {
    cat(sprintf(
      "- %s: %d, allowed %d (%s). See AGENTS.md; list the lines with --list=%s\n",
      rule, count[[rule]], pin[[rule]], describe(rule), rule
    ))
  }
  quit(status = 1)
}
lower <- names(found)[count < pin]
if (length(lower)) {
  cat("\nBelow their pins; lower them in .github/scripts/conventions-pins.txt:\n")
  cat(sprintf("- %s %d", lower, count[lower]), sep = "\n")
}
cat("\nconventions check passed\n")
