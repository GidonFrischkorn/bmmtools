#' Print and plot a design check
#'
#' `format()` returns the report of [design_check()] as lines of text and
#' `print()` prints them: the design, the values given and the link values
#' used, then per design the rates that answer the question, each with its
#' Wilson 95 % interval over the replications. Rows of fits that did not
#' converge are left out, as [summary()][summary.bmmtools_recovery()]
#' leaves them out, and counted in the first lines. No verdict is printed:
#' [smallest_design()] gives one for a target you choose.
#'
#' `plot()` draws [plot_design()] with defaults read from the object: with
#' conditions, the detection rate of the effects; without, the correlation
#' between true and estimated subject values. The design variable with more
#' values is the x axis (`n_trials` on a tie) and the other the colour.
#'
#' @param x A `bmmtools_design_check` object.
#' @param ... For `plot()`, arguments of [plot_design()] that replace the
#'   defaults. Unused by `format()` and `print()`.
#'
#' @return `format()`: a character vector, one element per line. `print()`:
#'   `x`, invisibly. `plot()`: a ggplot object.
#'
#' @section Reading the report:
#' * **Effects**: the share of replications whose interval for the effect
#'   excludes 0 (`detected`), the share whose estimate has the sign of the
#'   true effect, and the mean interval width on the link scale.
#' * **No true effect**: a parameter given the same value in every
#'   condition. Its effect is still estimated, and the share of intervals
#'   that exclude 0 is a false-positive rate.
#' * **Individual differences**: the correlation between true and
#'   estimated subject values, with its interval, and the reliability of
#'   the subject estimates.
#' * **Parameters**: bias, coverage and interval width of the population
#'   values.
#'
#' @examples
#' \dontrun{
#' x <- design_check(...)
#' x
#' plot(x)
#' plot(x, metric = "sign_recovery")
#' }
#'
#' @name design_check_methods
NULL

#' @rdname design_check_methods
#' @export
format.bmmtools_design_check <- function(x, ...) {
  echo <- attr(x, "design_check")
  if (!is.list(echo) || !identical(echo$version, 1L)) {
    return(c(
      paste(
        "A design check recorded by a newer bmmtools; its report is not",
        "known here, so the recovery object is shown."
      ),
      utils::capture.output(print(structure(
        x,
        class = setdiff(class(x), "bmmtools_design_check")
      )))
    ))
  }
  conditions <- echo$conditions
  link_pars <- echo$link_pars
  summ <- summary(x)
  cells <- attr(x, "cells")
  design_label <- function(row) {
    paste0(
      summ$n_subjects[[row]], " subjects x ", summ$n_trials[[row]],
      " trials"
    )
  }

  n_conditions <- max(1L, length(conditions))
  lines <- c(
    paste0(
      "Design check of a <", utils::tail(echo$model$class, 1L),
      "> model, ",
      if (identical(echo$fit, "sampling")) "full sampling" else echo$fit
    ),
    paste0(
      "Subjects: ", paste(echo$n_subjects, collapse = ", "),
      "; trials per condition: ", paste(echo$n_trials, collapse = ", "),
      if (n_conditions > 1L) {
        paste0(
          " (per subject: ",
          paste(echo$n_trials * n_conditions, collapse = ", "), ")"
        )
      }
    ),
    if (!is.null(conditions)) {
      paste0(
        "Conditions: ", conditions[[1L]], " (reference), ",
        paste(conditions[-1L], collapse = ", ")
      )
    },
    paste0(
      "Replications: ", echo$reps, "; fits converged: ",
      sum(cells$converged %in% TRUE), " of ", nrow(cells)
    ),
    paste0(
      "Priors: ",
      if (identical(echo$prior, "user")) {
        "given in the call"
      } else {
        "bmm's defaults"
      }
    ),
    "",
    "Values (natural, then link scale):"
  )
  for (i in seq_len(nrow(link_pars))) {
    lines <- c(lines, paste0(
      "  ", link_pars$parameter[[i]],
      if (!is.na(link_pars$condition[[i]])) {
        paste0(" in ", link_pars$condition[[i]])
      },
      ": ", format_number(link_pars$natural[[i]], 3), " -> ",
      link_pars$link[[i]], " ", format_number(link_pars$link_value[[i]], 3)
    ))
  }
  lines <- c(lines, paste(
    "Between-subject SDs on the link scale, with the subjects'",
    "10th to 90th percentile:"
  ))
  z <- stats::qnorm(0.9)
  reference <- if (is.null(conditions)) NA_character_ else conditions[[1L]]
  for (p in names(echo$sds)) {
    row <- link_pars$parameter == p &
      (is.na(link_pars$condition) | link_pars$condition %in% reference)
    centre <- link_pars$link_value[row][[1L]]
    link <- link_pars$link[row][[1L]]
    range <- if (link %in% joint_links()) {
      paste0(
        format_number(centre - z * echo$sds[[p]], 2), " to ",
        format_number(centre + z * echo$sds[[p]], 2),
        " on the link scale"
      )
    } else {
      bounds <- inverse_link(centre + c(-1, 1) * z * echo$sds[[p]], link)
      paste(format_number(min(bounds), 3), "to", format_number(max(bounds), 3))
    }
    lines <- c(lines, paste0(
      "  ", p, " ", format_number(echo$sds[[p]], 2), ": ", range
    ))
  }
  if (length(echo$effect_sds) > 0L) {
    lines <- c(lines, paste(
      "Effect SDs on the link scale, with the subjects' effects at the",
      "10th and 90th percentile around the population effect:"
    ))
    for (p in names(echo$effect_sds)) {
      s1 <- echo$effect_sds[[p]]
      lines <- c(lines, paste0(
        "  ", p, " ", format_number(s1, 2), ": population effect -",
        format_number(z * s1, 2), " to +", format_number(z * s1, 2)
      ))
    }
  }

  if (!is.null(conditions)) {
    effect_rows <- which(summ$level == "effect")
    truth <- vapply(effect_rows, function(r) {
      design_effect_truth(
        summ$term[[r]], link_pars, conditions,
        echo$condition_col
      )$link
    }, double(1))
    for (block in c("effects", "null")) {
      rows <- effect_rows[if (block == "effects") truth != 0 else truth == 0]
      if (length(rows) == 0L) next
      lines <- c(lines, "", if (block == "effects") {
        "Effects (detected: the interval excludes 0):"
      } else {
        "No true effect (detected is the false-positive rate):"
      })
      for (term in unique(summ$term[rows])) {
        effect <- design_effect_truth(
          term, link_pars, conditions,
          echo$condition_col
        )
        lines <- c(lines, paste0(
          "  ", effect$parameter, ": ", effect$condition, " - ",
          conditions[[1L]], ", ", format_number(effect$from, 3), " -> ",
          format_number(effect$to, 3), ", ", effect$link_name, " scale ",
          format_number(effect$link, 3)
        ))
        if (effect$note) {
          lines <- c(lines, paste0(
            "    ", effect$parameter, " is the same in both conditions on ",
            "the natural scale; its softmax link value changes because ",
            paste(effect$changed, collapse = " and "),
            if (length(effect$changed) == 1L) " does." else " do."
          ))
        }
        for (r in rows[summ$term[rows] == term]) {
          lines <- c(lines, paste0(
            "    ", design_label(r), ": ",
            if (summ$n[[r]] == 0L || is.na(summ$detected[[r]])) {
              "no converged fit"
            } else if (block == "effects") {
              paste0(
                "detected ", format_rate(summ$detected[[r]], summ$n[[r]]),
                ", sign recovered ",
                format_rate(summ$sign_recovery[[r]], summ$n[[r]]),
                ", interval width ", format_number(summ$ci_width[[r]], 2)
              )
            } else {
              paste0(
                "false-positive rate ",
                format_rate(summ$detected[[r]], summ$n[[r]])
              )
            }
          ))
        }
      }
    }
  }

  subject_rows <- which(summ$level == "subject")
  if (length(subject_rows) > 0L) {
    lines <- c(lines, "", paste(
      "Individual differences (r between true and estimated subject",
      "values, reliability):"
    ))
    for (term in unique(summ$term[subject_rows])) {
      lines <- c(lines, paste0("  ", term, ":"))
      for (r in subject_rows[summ$term[subject_rows] == term]) {
        lines <- c(lines, paste0(
          "    ", design_label(r), ": ",
          if (is.na(summ$r[[r]])) {
            "no correlation (no converged fit or no variation)"
          } else {
            paste0(
              "r ", format_number(summ$r[[r]], 2), " [",
              format_number(summ$r_low[[r]], 2), ", ",
              format_number(summ$r_high[[r]], 2), "], reliability ",
              format_number(summ$reliability_true[[r]], 2)
            )
          }
        ))
      }
    }
  }

  population_rows <- which(summ$level == "population")
  lines <- c(lines, "", "Parameters (population values):")
  for (term in unique(summ$term[population_rows])) {
    lines <- c(lines, paste0("  ", term, ":"))
    for (r in population_rows[summ$term[population_rows] == term]) {
      lines <- c(lines, paste0(
        "    ", design_label(r), ": ",
        if (summ$n[[r]] == 0L || is.na(summ$bias[[r]])) {
          "no converged fit"
        } else {
          paste0(
            "bias ", format_number(summ$bias[[r]], 3), ", coverage ",
            format_rate(summ$coverage[[r]], summ$n[[r]]),
            ", interval width ", format_number(summ$ci_width[[r]], 2)
          )
        }
      ))
    }
  }
  c(
    lines, "",
    "Rates are shown with their Wilson 95 % interval over the replications.",
    paste(
      "For a verdict per design use `smallest_design(x, target = )`;",
      "`summary(x)` has the full table and `plot(x)` draws it."
    )
  )
}

#' @rdname design_check_methods
#' @export
print.bmmtools_design_check <- function(x, ...) {
  cat(format(x), sep = "\n")
  invisible(x)
}

#' @rdname design_check_methods
#' @export
plot.bmmtools_design_check <- function(x, ...) {
  echo <- attr(x, "design_check")
  sizes <- c(
    n_subjects = length(echo$n_subjects), n_trials = length(echo$n_trials)
  )
  x_axis <- if (sizes[["n_subjects"]] > sizes[["n_trials"]]) {
    "n_subjects"
  } else {
    "n_trials"
  }
  defaults <- if (is.null(echo$conditions)) {
    list(level = "subject", metric = "r")
  } else {
    list(type = "profile", level = "effect", metric = "detected")
  }
  defaults$x_axis <- x_axis
  defaults$color_by <- setdiff(names(sizes), x_axis)
  given <- list(...)
  defaults[names(given)] <- given
  do.call(plot_design, c(list(x), defaults))
}

# A rate with its Wilson interval over `n` replications, bounds clamped to
# [0, 1]
format_rate <- function(p, n) {
  if (is.na(p) || is.na(n) || n == 0L) {
    return("not available")
  }
  bounds <- wilson_interval(p, n)
  paste0(
    format_number(p, 2), " [",
    format_number(max(0, bounds$lower), 2), ", ",
    format_number(min(1, bounds$upper), 2), "]"
  )
}

# rounding can leave a negative zero, which prints as "-0.00"
format_number <- function(v, digits) {
  if (is.na(v)) {
    return("NA")
  }
  v <- round(v, digits)
  if (v == 0) v <- 0
  formatC(v, format = "f", digits = digits)
}

# What an effect term of a design check stands for: the parameter, the
# condition it contrasts with the reference, the natural values on both
# sides and the true link-scale effect. A softmax weight whose natural value
# is unchanged while its link value moves is marked for the report's note.
design_effect_truth <- function(term, link_pars, conditions, condition_col) {
  for (p in unique(link_pars$parameter)) {
    prefix <- paste0(p, "_", condition_col)
    if (!startsWith(term, prefix)) next
    j <- suppressWarnings(as.integer(substring(term, nchar(prefix) + 1L)))
    if (is.na(j) || j < 1L || j >= length(conditions)) next
    rows <- link_pars[link_pars$parameter == p, ]
    from <- rows[rows$condition == conditions[[1L]], ]
    to <- rows[rows$condition == conditions[[j + 1L]], ]
    joint <- from$link %in% joint_links()
    group <- link_pars[link_pars$link %in% joint_links(), ]
    changed <- character()
    if (joint) {
      moved <- vapply(unique(group$parameter), function(q) {
        g <- group[group$parameter == q, ]
        g$natural[g$condition == conditions[[1L]]] !=
          g$natural[g$condition == conditions[[j + 1L]]]
      }, logical(1))
      changed <- unique(group$parameter)[moved]
    }
    link_effect <- to$link_value - from$link_value
    return(list(
      parameter = p,
      condition = conditions[[j + 1L]],
      from = from$natural,
      to = to$natural,
      link = if (identical(from$natural, to$natural) && !joint) {
        0
      } else {
        link_effect
      },
      link_name = from$link,
      note = joint && identical(from$natural, to$natural) &&
        length(changed) > 0L,
      changed = changed
    ))
  }
  list(link = NA_real_)
}
