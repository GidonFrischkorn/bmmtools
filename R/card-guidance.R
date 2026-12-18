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
#'   `label` is set on the `r_median` rows only: `"good"` from 0.90,
#'   `"adequate"` from 0.80, `"limited"` from 0.70, `"not recommended"`
#'   below, and `NA` where `r_median` is `NA`.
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
    level = c(
      "population", NA, NA, NA, "subject", NA, NA, NA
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
  rows <- rows[order(match(rows$condition, designs), rows$item), ]
  design <- match(rows$condition, designs)
  label <- rep(NA_character_, nrow(rows))
  median_r <- rows$metric == "r_median"
  label[median_r] <- r_label(rows$value[median_r])
  tibble::tibble(
    condition = rows$condition,
    n_subjects = as.integer(plan$grid$n_subjects[design]),
    n_trials = as.integer(plan$grid$n_trials[design]),
    purpose = rows$purpose,
    term = rows$term,
    metric = rows$metric,
    value = rows$value,
    label = label
  )
}

# The words a card prints beside a median subject-level r. The cut points
# are constants of the label, not criteria of a plan: they gate nothing
# and are neither stored nor hashed.
r_label <- function(r) {
  as.character(cut(
    r,
    breaks = c(-Inf, 0.70, 0.80, 0.90, Inf),
    labels = c("not recommended", "limited", "adequate", "good"),
    right = FALSE
  ))
}
