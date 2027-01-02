# AGENTS.md

Rules for anyone, human or agent, who changes bmmtools.
`.github/CONTRIBUTING.md` says how to contribute; this file says what
the code, its comments, its documentation and its tests must look like.

## What the package is

bmmtools validates cognitive measurement models fitted with bmm: it
simulates data from known parameters, fits, and scores the result
(recovery, prior predictive checks, simulation-based calibration,
cross-checks), and runs all of it for one model from a validation plan.
One engine (simulate, fit, score); every check is a scorer on it.

## Package requirements

- R CMD check passes with bmm from CRAN and with bmm’s `develop` branch;
  CI runs both.
- bmm, brms and every other optional package stay in Suggests; the score
  layer installs and is tested without them. A call into an optional
  package sits behind
  [`rlang::check_installed()`](https://rlang.r-lib.org/reference/is_installed.html)
  with a reason.
- No `bmm:::` and no unexported bmm name. What bmmtools needs from bmm
  is asked for in a bmm issue.
- No [`set.seed()`](https://rdrr.io/r/base/Random.html) in package code.
  Randomness takes a `seed` argument, applied locally.
- Tests compile and sample no Stan model.
- Generated files are regenerated, never edited: `NAMESPACE` and `man/`
  (`devtools::document()`).

## Code

1.  **First principles.** bmmtools computes what it reports from the
    definition, in its own code: metrics, intervals, link functions,
    summaries, keys. A formula is written once, where a reader can see
    it, and called from everywhere else. No change replaces own code
    with a call into a package bmmtools does not already import, and a
    new Import or Suggests is a design decision the maintainer takes,
    never a refactoring step. The posterior checks are the one
    exception, decided by the maintainer: Pareto k (loo), power-scaling
    sensitivity (priorsense) and posterior predictive p-values
    ([`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html)) are
    computed by their owners, and bmmtools reduces and records them, so
    a user sees the numbers those packages print. Do not reimplement
    them.
2.  **One definition per concept.** A quantity (a metric, an interval),
    a rule (what a valid `seed` is, what identifies a fit), a contract
    (the columns of a result) and a sentence (a verdict’s criterion)
    each have one owner. A second place that needs it calls the owner.
    Before writing a check or a formula, search for it.
3.  **A file is named for what it holds.** A function lives in the file
    whose name suggests it; a helper used by several files lives in the
    file of its topic (`metrics.R`, `links.R`), not in the file of its
    first caller. A file that holds several topics is split by topic, as
    moves only.
4.  **Helpers.** A helper is extracted when it has two call sites in
    `R/`, or when it is one of: an S3 method or another dispatch target
    (a function stored in a table and looked up at run time); a seam a
    test replaces (`.fitter`, a probe of the machine); a numerical or
    parsing unit a test calls directly (a metric, a link, a key); a
    validation stage (takes arguments, returns the validated value or
    nothing, stops with its own message). Anything else with one caller
    is inlined. A helper of four lines or fewer needs three callers. A
    helper takes its inputs as arguments and returns its result: no
    `<<-`, no reading a caller’s local variable, no message template
    that is interpolated in another function’s frame.
5.  **Long functions.** An exported function reads top to bottom in
    phases: check the arguments, resolve the inputs, do the work,
    assemble the result. A phase is a named step only under rule 4.
    Sibling entry points check a shared argument with the same function.
6.  **Messages** use cli, name the argument, say what was found and what
    is accepted. They carry no issue number and no internal function
    name.

## Comments

7.  **Comments say why, not what.** A comment that restates the next
    line or narrates steps is deleted. A comment states a fact the code
    cannot show: an assumption, a constraint of a dependency, why the
    obvious alternative is wrong. No banner blocks; a file that needs
    sections is split.
8.  **No development provenance** in code, tests, help pages, NEWS,
    articles or messages: no milestone or stage numbers, no decision
    ids, no dates of measurements, no review rounds, no names of files
    that are not in the repository, no account of what the code used to
    do. A fact found by measurement stays as a fact in the present tense
    with the condition it depends on (“rstan recompiles on every call”,
    “bmm before 1.5.0 names the location `mu1`”); when, by whom and in
    which session it was found is not part of the fact. The history of a
    decision belongs in the commit message and the pull request.
9.  **Internal functions get no roxygen block**: no `@param`, `@return`
    or `@noRd`. What a reader needs is a plain `#` comment of one to
    three lines above the definition saying why the function exists and
    what it assumes; the argument names and the body say the rest.

## Documentation

10. **Help pages are for the person calling the function**: what it
    does, each argument, the value, what must be known to read the
    output, an example. How it is implemented, how a default was arrived
    at and what was measured on the way are left out; where a user needs
    the reasoning to use the function well, it goes in an article and
    the help page links to it. One-line methods (`[`, `print`) share a
    page.
11. **NEWS** entries are written for a user: the symptom they saw or the
    feature they get, what changes in their call or output, and what to
    do, in under 100 words. They name exported functions and arguments
    only, and give the issue number. How the fix works, cache keys,
    hashes and test changes do not appear; a change only a contributor
    notices goes under `## Developer-facing changes`, one line.
12. **Articles** show results a reader can reproduce from the scripts
    beside them and say which versions produced them once, in the
    session information, not in the running text.

## Tests

13. A behaviour change (new or changed output, error, warning or message
    condition) comes with a test. A refactor, a rename, a moved or
    inlined helper adds none: the tests that covered the behaviour still
    cover it, and a test that called a removed helper is rewritten
    against the function that now holds the code.
14. A test reaches code through an exported function or an S3 generic.
    An internal function is called directly only when it is a numerical
    or parsing unit that the exported surface cannot drive in a few
    lines, and then the title names the behaviour, not the function.
15. An expected value comes from the definition, a hand computation or
    an independent implementation, never from the output of the code
    under test. A tolerance allows for the estimator’s bias as well as
    its Monte Carlo error.
16. Cases that differ in one input and one expectation are one table and
    one loop, with the case named in the failure message.
17. Test titles and comments follow rules 7 and 8.
18. Tests that need bmm skip by model (`skip_if_no_bmm_model()`), not
    only by package.

## Scope

Rules 4, 7, 8, 9, 10 and 14 bind the lines a pull request adds or
changes. Existing code is brought to them by the code-health work
tracked in its umbrella issue, file by file; stripping them by hand on a
feature branch conflicts with that work.

## Check

`Rscript .github/scripts/check-conventions.R`, run from the package
root, counts what the package requirements and rules 4, 8, 9, 11 and 17
forbid, issue numbers written outside `NEWS.md` and outside a link, and
lines in `man/` with a character not known to print in the PDF manual
(write a formula as `\eqn{latex}{ascii}`). It fails when a count is
above its pin in `.github/scripts/conventions-pins.txt`; CI runs it on
every pull request. A pin is lowered by the pull request that removes
the lines and is never raised.
