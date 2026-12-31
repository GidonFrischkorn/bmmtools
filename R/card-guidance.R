#' What each design of a validation supports
#'
#' `r lifecycle::badge("experimental")`
#'
#' Per design of the plan's grid, the numbers a reader needs to choose a
#' design for a purpose: how wide the interval on a population mean is,
#' how well a between-subject correlation is estimated and detected, how
#' closely the subject estimates follow the true values, and how many
#' fits had sampling problems. Nothing here gates the headline; the
#' verdicts are in [verdict_table()].
#'
#' @param result A `bmmtools_validation`, as [run_validation()] returns it.
#'
#' @return A tibble with one row per design and item, with the columns
#'   `condition` (the design as `"<subjects> x <trials>"`), `n_subjects`,
#'   `n_trials`, `purpose`, `term`, `metric`, `value` and `label`. The
#'   values are rows of the result's [card_numbers()]:
#'   * `"population means"`: `ci_width`, the mean width of the interval
#'     on each population parameter, on its natural scale.
#'   * `"correlations"`: per between-subject correlation, `ci_width`,
#'     `power` (the share of fits whose interval excludes 0, for a
#'     correlation that is not 0) and `false_positive_rate` (the same
#'     share, for a correlation that is 0).
#'   * `"subject estimates"`: `r_median`, the median over replications of
#'     the correlation of the subject estimates with their true values,
#'     for each parameter that varies between subjects (see
#'     [summary()][summary.bmmtools_recovery()]).
#'   * `"sampling"`: `n_cells`, the fits of the design,
#'     `n_failed_rhat_divergent`, those over the Rhat or divergence bar or
#'     without a fit, and `n_low_ess_only`, those that fail on the
#'     effective sample size alone.
#'
#'   A row whose value is not defined is kept with `NA`: the power of a
#'   correlation that is 0, the false-positive rate of one that is not.
#'
#'   `label` is set on the `r_median` rows only: `"good"` from 0.90,
#'   `"adequate"` from 0.80, `"limited"` from 0.70, `"not recommended"`
#'   below, and `NA` where `r_median` is `NA`. The attribute `"digits"`
#'   gives, for each `r_median` row, the significant digits at which the
#'   value prints with its own label (three, or more where rounding to
#'   three would cross a cut point: 0.79985 is not printed as 0.8), and
#'   `NA` for every other row.
#'
#'   A result stored before the guidance was recorded gives the items its
#'   stored numbers hold, with a message that the table is incomplete;
#'   [rejudge_validation()] computes the full table from its stored stages,
#'   without a fit.
#'
#' @section Reading the labels:
#' A correlation of estimates with true values grows with the spread of
#' the true values: the same design measures a population that differs
#' more between subjects better. The labels therefore hold for the
#' between-subject SDs the plan simulates (`plan$sds`), and a study of a
#' population with less spread needs more than the label suggests.
#'
#' @seealso [run_validation()], which stores it as `guidance`;
#'   [card_numbers()].
#'
#' @examples
#' \dontrun{
#' result <- run_validation(plan, "validation/ezdm")
#' card_guidance(result)
#' }
#'
#' @export
card_guidance <- function(result) {
  check_validation_result(result)
  numbers <- numbers_of(result)
  plan <- result$plan
  items <- tibble::tibble(
    purpose = c(
      "population means", rep("correlations", 3L), "subject estimates",
      rep("sampling", 3L)
    ),
    stage = c(
      "recovery", rep("individual_differences", 3L), "recovery",
      rep("computation", 3L)
    ),
    # the model's own estimate of a correlation, as in its verdict
    level = c(
      "population", rep("model", 3L), "subject", NA, NA, NA
    ),
    metric = c(
      "ci_width", "ci_width", "power", "false_positive_rate", "r_median",
      "n_cells", "n_failed_rhat_divergent", "n_low_ess_only"
    )
  )
  designs <- unname(design_labels(plan$grid))
  # a parameter that does not vary between subjects has no subject estimates
  # to speak of, as in the recovery verdict
  varying <- varying_parameters(plan$sds)
  rows <- dplyr::bind_rows(lapply(seq_len(nrow(items)), function(i) {
    at <- numbers$stage == items$stage[[i]] &
      numbers$metric == items$metric[[i]] &
      numbers$condition %in% designs
    if (!is.na(items$level[[i]])) at <- at & numbers$level %in% items$level[[i]]
    if (identical(items$level[[i]], "subject")) {
      at <- at & numbers$term %in% varying
    }
    picked <- numbers[at, c("condition", "term", "metric", "value")]
    picked$purpose <- rep(items$purpose[[i]], nrow(picked))
    picked$item <- rep(i, nrow(picked))
    picked
  }))
  # numbers stored before the guidance hold the stages but not its metrics;
  # numbers computed here, or stored by a run since, hold every metric of
  # a stage that ran, with NA where the value is not defined
  if (!is.null(result$numbers)) {
    keys <- paste(numbers$stage, numbers$level)
    stored <- unique(keys)
    recorded <- unique(keys[numbers$metric %in% c("r_median", "power")])
    expected <- c("recovery subject", "individual_differences model")
    if (any(expected %in% stored & !expected %in% recorded)) {
      cli::cli_inform(c(
        "This result was stored before the guidance was recorded.",
        "i" = "The table holds only the items its stored numbers hold.",
        "i" = "{.fn rejudge_validation} computes the full table from the \\
               stored stages, without a fit."
      ))
    }
  }
  rows <- rows[order(match(rows$condition, designs), rows$item), ]
  design <- match(rows$condition, designs)
  label <- rep(NA_character_, nrow(rows))
  median_r <- rows$metric == "r_median"
  label[median_r] <- r_label(rows$value[median_r])
  digits <- rep(NA_integer_, nrow(rows))
  # three significant digits, or more where the rounded number would fall
  # under another label; signif() at 17 digits returns the double itself,
  # so the loop ends
  digits[median_r] <- vapply(rows$value[median_r], function(x) {
    if (is.na(x)) {
      return(NA_integer_)
    }
    d <- 3L
    while (!identical(r_label(signif(x, d)), r_label(x))) d <- d + 1L
    d
  }, integer(1), USE.NAMES = FALSE)
  out <- tibble::tibble(
    condition = rows$condition,
    n_subjects = as.integer(plan$grid$n_subjects[design]),
    n_trials = as.integer(plan$grid$n_trials[design]),
    purpose = rows$purpose,
    term = rows$term,
    metric = rows$metric,
    value = rows$value,
    label = label
  )
  # an attribute, not a column: how a card prints a value, not a value
  attr(out, "digits") <- digits
  out
}

# The words a card prints beside a median subject-level r, each with the
# lowest r it holds for; an r below them all is "not recommended". They are
# constants of the label, not criteria of a plan: they gate nothing and are
# neither stored nor hashed.
r_label_cuts <- function() {
  c(limited = 0.70, adequate = 0.80, good = 0.90)
}

r_label <- function(r) {
  cuts <- r_label_cuts()
  as.character(cut(
    r,
    breaks = c(-Inf, cuts, Inf), labels = c("not recommended", names(cuts)),
    right = FALSE
  ))
}
