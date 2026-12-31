# What the card's template writes its page with: escaped text, elements,
# folds and tables. Nothing here knows what a validation is.

# Text for the page. The backtick is escaped too: the page passes Pandoc inside
# fences of backticks, and a text that holds one could end them.
esc <- function(x) {
  x <- ifelse(is.na(x), "\u2013", as.character(x))
  for (pair in list(
    c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"), c("\"", "&quot;"),
    c("`", "&#96;")
  )) {
    x <- gsub(pair[[1L]], pair[[2L]], x, fixed = TRUE)
  }
  x
}

# A name in a table: it breaks after an underscore where its column is narrow
esc_name <- function(x) gsub("_", "_<wbr>", esc(x), fixed = TRUE)

# A message, whose backticks set code
esc_message <- function(x) gsub("&#96;(.*?)&#96;", "<code>\\1</code>", esc(x))

# An element around `...`, which is HTML already. An attribute that is `NULL`
# or `NA` is left out, and one that is `TRUE` stands without a value.
el <- function(name, ..., attrs = list()) {
  attrs <- attrs[!vapply(attrs, function(a) is.null(a) || is.na(a), NA)]
  set <- vapply(names(attrs), function(key) {
    value <- if (!isTRUE(attrs[[key]])) sprintf('="%s"', esc(attrs[[key]]))
    paste0(" ", key, value)
  }, character(1))
  paste0(
    "<", name, paste(set, collapse = ""), ">",
    paste(c(...), collapse = ""), "</", name, ">"
  )
}

para <- function(..., class = NULL) {
  el("p", esc(paste0(...)), attrs = list(class = class))
}

# Prose a plan holds is Markdown: it leaves the page's raw block, so that
# Pandoc reads it, and the block opens again behind it
fence <- strrep("`", 6L)
prose <- function(x) {
  if (length(x) == 0L) {
    return(NULL)
  }
  text <- paste(x, collapse = "\n\n")
  paste0("\n", fence, "\n\n", text, "\n\n", fence, "{=html}\n")
}

icon <- function(name, size = 20L) {
  path <- c(
    good = "M5 12.5l4.5 4.5L19 7.5", bad = "M7 7l10 10M17 7L7 17",
    none = "M7 12h10", chevron = "M9 6l6 6-6 6"
  )[[name]]
  sprintf(
    paste0(
      '<svg viewBox="0 0 24 24" width="%d" height="%d" aria-hidden="true">',
      '<path d="%s"/></svg>'
    ),
    size, size, path
  )
}

chevron <- function() {
  el("span", icon("chevron", 16L), attrs = list(class = "ic chevron"))
}

# A row of a list that opens: `lead` stands before the title, `result` at the
# right end
fold <- function(title, ..., lead = NULL, sub = NULL, result = NULL,
                 tone = NULL, open = FALSE, id = NULL, class = NULL) {
  el("details",
    el(
      "summary", lead,
      el("span", title, if (!is.null(sub)) el("small", esc(sub)),
        attrs = list(class = "q")
      ),
      el("span", if (!is.null(result)) esc(result),
        attrs = list(class = paste(c("res", tone), collapse = " "))
      ),
      chevron()
    ),
    el("div", ..., attrs = list(class = "in")),
    attrs = list(
      class = paste(c("check", if (is.null(lead)) "flat", class),
        collapse = " "
      ),
      id = id, open = if (open) TRUE
    )
  )
}

# A fold inside a panel or another fold, a line of text with an arrow
small_fold <- function(title, ..., id = NULL) {
  el("details",
    el("summary", chevron(), el("span", esc(title))), ...,
    attrs = list(class = "plain", id = id)
  )
}

# An area that scrolls, which the keyboard reaches and a screen reader names
scroll_area <- function(name, content, class = "scroll") {
  el("div", content, attrs = list(
    class = class, tabindex = "0", role = "region", "aria-label" = name
  ))
}

# A table in an area that scrolls. `columns` is a list of `column()`s; the
# first one heads its row. `rows` holds one named list of attributes per row,
# or nothing.
column <- function(head, cells, num = FALSE, attrs = list()) {
  list(head = head, cells = cells, num = num, attrs = attrs)
}
# The caption stays in view where the table is wider than its area
table_caption <- function(caption, note = NULL) {
  el("caption", el("span", esc(paste(c(caption, note), collapse = ". "))))
}
html_table <- function(columns, caption, rows = NULL, note = NULL,
                       attrs = list()) {
  columns <- columns[lengths(columns) > 0L]
  heads <- vapply(columns, function(col) {
    el("th", col$head, attrs = c(
      list(scope = "col", class = if (col$num) "n"), col$attrs
    ))
  }, character(1))
  cells <- vapply(seq_along(columns), function(j) {
    col <- columns[[j]]
    name <- if (j == 1L) "th" else "td"
    open <- paste0(
      "<", name, if (j == 1L) ' scope="row"', if (col$num) ' class="n"', ">"
    )
    paste0(open, col$cells, "</", name, ">")
  }, character(length(columns[[1L]]$cells)))
  cells <- matrix(cells, ncol = length(columns))
  lines <- vapply(seq_len(nrow(cells)), function(i) {
    el("tr", cells[i, ], attrs = if (is.null(rows)) list() else rows[[i]])
  }, character(1))
  scroll_area(caption, el("table",
    table_caption(caption, note),
    el("thead", el("tr", heads)), el("tbody", lines),
    attrs = c(list(class = "data"), attrs)
  ))
}

# Named values, one line each; the names are HTML, as the values are
definitions <- function(values, class = "kv") {
  el("dl",
    sprintf("<div><dt>%s</dt><dd>%s</dd></div>", names(values), values),
    attrs = list(class = class)
  )
}

# Several things in a sentence
listing <- function(x, last = "and") {
  if (length(x) < 2L) {
    return(paste(x))
  }
  paste(paste(x[-length(x)], collapse = ", "), last, x[[length(x)]])
}
