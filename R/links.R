#' The link vocabulary
#'
#' The link names `inverse_link()` understands, in the order bmm's
#' `link_transform()` lists them.
#'
#' @return A character vector of the twelve supported link names.
#' @noRd
link_vocabulary <- function() {
  c(
    "identity", "log", "softplus", "log1p", "logm1", "inverse",
    "sqrt", "logit", "probit", "tan_half", "loglog", "cloglog"
  )
}

#' Transform values from the link scale to the natural scale
#'
#' Cognitive measurement models are estimated on a link scale that keeps
#' parameters unconstrained --- a memory precision is sampled as
#' `log(kappa)`, a mixture weight as `logit(theta)` --- while readers
#' interpret them on the natural scale. `inverse_link()` is the
#' back-transform, applied by [recover()] to estimates, interval bounds
#' and generating values alike so that both sides of a recovery
#' comparison are on the same scale.
#'
#' The vocabulary and the closed forms are those of bmm's
#' `link_transform()`. Where the installed bmm exports that function (bmm
#' 1.5.0 and later), `inverse_link()` checks its arguments and returns
#' what `bmm::link_transform(x, link, inverse = TRUE)` computes. bmmtools
#' also carries the same twelve closed forms itself and uses them with an
#' earlier bmm and without bmm, so that scoring does not need bmm
#' installed. A test holds the two to identical values, the edges of the
#' double range included.
#'
#' @param x A numeric vector of values on the link scale. `NA` is passed
#'   through at its own position.
#' @param link A single string naming the link: one of `"identity"`,
#'   `"log"`, `"softplus"`, `"log1p"`, `"logm1"`, `"inverse"`, `"sqrt"`,
#'   `"logit"`, `"probit"`, `"tan_half"`, `"loglog"` or `"cloglog"`.
#'   `NULL` is a synonym for `"identity"`.
#'
#' @return A double vector the same length as `x`, on the natural scale.
#'
#' @details
#' Values outside a link's natural domain are transformed as R computes
#' them rather than being replaced by `NA`: `inverse_link(0, "inverse")`
#' is `Inf` and `inverse_link(-2, "sqrt")` is `4`. In a scoring pipeline
#' a visible `Inf` is safer than a silent `NA`, which would be absorbed
#' by a metric's missing-data guard and reported as a smaller sample
#' rather than as a problem.
#'
#' `"softplus"` is the one link whose closed form, `log(1 + exp(x))`,
#' overflows before its value does: from `x = 710` on `exp(x)` is `Inf`
#' in double precision while the value is `x` itself. There
#' `inverse_link()` returns `x`, as bmm does, and a `NaN` comes back as
#' `NA`.
#'
#' @examples
#' inverse_link(c(-1, 0, 1), "log")
#' inverse_link(0, "logit")
#'
#' # a precision sampled on the log scale, back on its own scale
#' inverse_link(c(1.6, 2.3), "log")
#'
#' @export
inverse_link <- function(x, link) {
  if (is.null(link)) link <- "identity"

  if (!is.character(link) || length(link) != 1L || is.na(link)) {
    cli::cli_abort(
      "{.arg link} must be a single string, not {.obj_type_friendly {link}}."
    )
  }
  if (!link %in% link_vocabulary()) {
    cli::cli_abort(c(
      "{.arg link} must be one of {.val {link_vocabulary()}}, \\
       not {.val {link}}.",
      i = "The vocabulary follows bmm's own link table."
    ))
  }
  # logical is excluded deliberately: TRUE/FALSE reaching a link
  # transform means something upstream went wrong, and coercing it to
  # 1/0 would hide that.
  if (!is.numeric(x)) {
    cli::cli_abort(
      "{.arg x} must be a numeric vector, not {.obj_type_friendly {x}}."
    )
  }

  x <- as.double(x)

  if (bmm_exports("link_transform")) {
    # as.double(): bmm keeps a matrix's dimensions and returns a logical
    # NA for an input that is all NaN
    return(as.double(bmm_link_transform(x, link)))
  }

  out <- switch(link,
    identity = x,
    log = exp(x),
    softplus = softplus_inverse(x),
    log1p = expm1(x),
    logm1 = exp(x) + 1,
    inverse = 1 / x,
    sqrt = x^2,
    logit = stats::plogis(x),
    probit = stats::pnorm(x),
    tan_half = 2 * atan(x),
    loglog = exp(-exp(x)),
    cloglog = -expm1(-exp(x))
  )
  as.double(out)
}

#' `log(1 + exp(x))` without the overflow
#'
#' bmm's form: where `exp(x)` is `Inf` the value is `x` to double
#' precision. `ifelse()` turns a `NaN` into `NA`, as it does in bmm, so
#' the two agree there as well.
#' @noRd
softplus_inverse <- function(x) {
  out <- log1p(exp(x))
  ifelse(out < Inf, out, x)
}

#' bmm's own inverse link, where bmm exports it
#'
#' Looked up at call time, as [bmm_fun()] looks its four functions up:
#' the bmm on CRAN before 1.5.0 has no exported `link_transform()`, and a
#' literal `bmm::link_transform` would be a reference to a missing export
#' there. Called only after [bmm_exports()] said the function exists.
#' @noRd
bmm_link_transform <- function(x, link) {
  getExportedValue("bmm", "link_transform")(x, link, inverse = TRUE)
}

#' The link of a term, looked up by name and then by prefix
#'
#' A task cell is named `<par>_<coef>` and a component parameter
#' `<comp>_<par>`, so a link table keyed by parameter does not list those
#' terms. The exact name wins; otherwise the longest name in `links` that
#' is followed by `_` in the term, so that `kappa2_task1` takes the link
#' of `kappa2` and not of `kappa`. A term with neither, such as a
#' covariate, is `"identity"`.
#'
#' @param term A character vector of terms.
#' @param links A named character vector or list mapping a parameter to a
#'   link name, or `NULL`.
#' @return A character vector of link names, one per term.
#' @noRd
link_of <- function(term, links) {
  nms <- names(links)
  vapply(term, function(t) {
    if (t %in% nms) {
      return(as.character(links[[t]]))
    }
    prefixes <- nms[startsWith(t, paste0(nms, "_"))]
    if (length(prefixes) == 0L) {
      return("identity")
    }
    as.character(links[[prefixes[[which.max(nchar(prefixes))]]]])
  }, character(1), USE.NAMES = FALSE)
}

#' Links with no elementwise inverse
#'
#' `softmax` (D56): `mixture3p`'s `thetat` and `thetant` are log weights
#' against a guessing weight fixed at 0, and a trial's probabilities are
#' the softmax of the whole group, which at set size 1 drops the lure
#' weight. No inverse of one term gives a natural value, so such a term
#' reaches a generator, and is scored, on the link scale.
#'
#' @noRd
joint_links <- function() {
  "softmax"
}

#' A term's values on the natural scale, or left alone under a joint link
#'
#' The internal counterpart of [inverse_link()], which stays elementwise
#' and keeps refusing a joint link by name.
#'
#' @noRd
natural_value <- function(x, link) {
  if (link %in% joint_links()) {
    return(as.double(x))
  }
  inverse_link(x, link)
}

#' The terms whose link is joint, so that stay on the link scale
#'
#' @param terms A character vector of terms, task or component terms
#'   included (see [link_of()]).
#' @noRd
joint_link_terms <- function(terms, links) {
  terms <- unique(as.character(terms))
  if (length(terms) == 0L || is.null(links)) {
    return(character())
  }
  terms[link_of(terms, links) %in% joint_links()]
}

#' Say which terms a natural-scale request leaves on the link scale
#' @noRd
inform_joint_link_terms <- function(terms) {
  if (length(terms) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_inform(c(
    "{.val {terms}} {?has/have} a {.val softmax} link, with no inverse \\
     for one term alone, so {?it is/they are} scored on the link scale.",
    i = "Their {.field scale} column reads {.val link}, where there is one."
  ))
}
