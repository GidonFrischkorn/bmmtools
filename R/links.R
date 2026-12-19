# the names inverse_link() understands, in the order of bmm's link_transform()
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
#' The vocabulary and the values are those of bmm's `link_transform()`
#' with `inverse = TRUE`. `inverse_link()` computes them itself and
#' needs no bmm.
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
#' `inverse_link()` returns `x`, and a `NaN` comes back as `NA`.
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

  out <- switch(link,
    identity = x,
    log = exp(x),
    # where exp(x) overflows the value is x to double precision; ifelse()
    # turns a NaN into NA, as bmm's link_transform() does
    softplus = ifelse(log1p(exp(x)) < Inf, log1p(exp(x)), x),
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

# The natural-to-link direction: the closed-form inverse of inverse_link() for
# the same vocabulary. A value outside the range inverse_link() can produce
# stops here, where the message can name it, instead of coming back as NaN.
# Written without bmm so the file loads without it.
to_link <- function(x, link) {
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
  if (!is.numeric(x)) {
    cli::cli_abort(
      "{.arg x} must be a numeric vector, not {.obj_type_friendly {x}}."
    )
  }
  x <- as.double(x)

  # the range of inverse_link(., link), as a predicate and its wording
  domain <- switch(link,
    identity = list(ok = function(v) TRUE, text = "any number"),
    log = list(ok = function(v) v > 0, text = "above 0"),
    softplus = list(ok = function(v) v > 0, text = "above 0"),
    log1p = list(ok = function(v) v > -1, text = "above -1"),
    logm1 = list(ok = function(v) v > 1, text = "above 1"),
    inverse = list(ok = function(v) v != 0, text = "different from 0"),
    sqrt = list(ok = function(v) v >= 0, text = "at least 0"),
    logit = list(
      ok = function(v) v > 0 & v < 1, text = "strictly between 0 and 1"
    ),
    probit = list(
      ok = function(v) v > 0 & v < 1, text = "strictly between 0 and 1"
    ),
    tan_half = list(
      ok = function(v) abs(v) < pi, text = "strictly between -pi and pi"
    ),
    loglog = list(
      ok = function(v) v > 0 & v < 1, text = "strictly between 0 and 1"
    ),
    cloglog = list(
      ok = function(v) v > 0 & v < 1, text = "strictly between 0 and 1"
    )
  )
  bad <- !is.na(x) & !domain$ok(x)
  if (any(bad)) {
    cli::cli_abort(c(
      "{.arg x} must be {domain$text} for the {.val {link}} link.",
      x = "Found {.val {unique(x[bad])}}."
    ))
  }

  out <- switch(link,
    identity = x,
    log = log(x),
    softplus = log(expm1(x)),
    log1p = log1p(x),
    logm1 = log(x - 1),
    inverse = 1 / x,
    sqrt = sqrt(x),
    logit = stats::qlogis(x),
    probit = stats::qnorm(x),
    tan_half = tan(x / 2),
    loglog = log(-log(x)),
    cloglog = log(-log1p(-x))
  )
  as.double(out)
}

# One condition's natural values on the link scale. `natural` is a named
# numeric vector and `links` the named vector of link strings that
# model_links_of() returns. The parameters under a softmax link form one
# group: they are probabilities, the remainder to 1 is the reference, and
# each link value is log(p) - log(1 - sum(p)), the rule bmm's simulation uses
# for weights on its native scale.
to_link_values <- function(natural, links) {
  if (!is.numeric(natural) || is.null(names(natural))) {
    cli::cli_abort("{.arg natural} must be a named numeric vector.")
  }
  link <- link_of(names(natural), links)
  out <- stats::setNames(double(length(natural)), names(natural))

  joint <- link %in% joint_links()
  for (i in which(!joint)) {
    out[[i]] <- to_link(natural[[i]], link[[i]])
  }
  if (any(joint)) {
    p <- natural[joint]
    total <- sum(p)
    if (anyNA(p) || any(p <= 0) || total >= 1) {
      cli::cli_abort(c(
        "The {.val softmax} group {.val {names(p)}} needs values above 0 \\
         that sum to less than 1.",
        x = "Found {.val {unname(p)}}, which sum to {.val {total}}."
      ))
    }
    out[joint] <- log(p) - log(1 - total)
  }
  out
}

# a task term is <par>_<coef> and a component term <comp>_<par>: exact name
# first, else the longest name followed by "_" (kappa2_task1 takes kappa2, not
# kappa); a term with neither, such as a covariate, is "identity"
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

# softmax: mixture3p's thetat and thetant are log weights against a guessing
# weight fixed at 0, and a trial's probabilities are the softmax of the group,
# which drops the lure weight at set size 1: no term has an inverse of its own
joint_links <- function() {
  "softmax"
}

# inverse_link() for one term, except that a term under a joint link is left
# on the link scale, where inverse_link() refuses the link by name
natural_value <- function(x, link) {
  if (link %in% joint_links()) {
    return(as.double(x))
  }
  inverse_link(x, link)
}

joint_link_terms <- function(terms, links) {
  terms <- unique(as.character(terms))
  if (length(terms) == 0L || is.null(links)) {
    return(character())
  }
  terms[link_of(terms, links) %in% joint_links()]
}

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
