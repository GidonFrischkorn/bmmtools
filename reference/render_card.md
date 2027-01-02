# Render the validation card of a result

**\[experimental\]**

## Usage

``` r
render_card(
  result,
  output,
  format = "html",
  template = NULL,
  quiet = TRUE,
  benchmark = NULL
)
```

## Arguments

- result:

  A `bmmtools_validation`, its `result.rds`, or the directory it was run
  in.

- output:

  The HTML file to write. Its directory is created if missing, and an
  existing file is replaced.

- format:

  `"html"`, the only format so far.

- template:

  `NULL` for the card bmmtools ships
  (`system.file("card", "card.qmd", package = "bmmtools")`), or the path
  to a Quarto document of your own that takes the parameter `result`,
  the path to a copy of `result` as an `.rds` file. In the copy the
  `source`, `package`, `version`, `call` and `date` of the plan's
  reference are the text the card shows (see Details), the results of a
  stale check are left out, and the element `card` holds what the
  shipped card says in words, such as the sentence under the verdict and
  the checks in their groups. Your template is rendered as `card.qmd` in
  a temporary directory, beside copies of the shipped template's helper
  functions, style and scripts, so a changed copy of the shipped
  template finds them. The element `card` and these files can change
  with a new version of bmmtools.

- quiet:

  Passed to
  [`quarto::quarto_render()`](https://quarto-dev.github.io/quarto-r/reference/quarto_render.html).

- benchmark:

  `NULL`, or a
  [`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)
  result or its record (as
  [`readRDS()`](https://rdrr.io/r/base/readRDS.html) gives back the
  `benchmark.rds` of
  [`write_benchmark_record()`](https://www.gfrischkorn.org/bmmtools/reference/write_benchmark_record.md))
  of the same model, run with the same bmm version and commit as
  `result`. The card then shows under "Does the sampler work reliably?"
  the benchmark's design and data rows, and per implementation its
  threads per chain, the median milliseconds per gradient in sampling
  and in warmup, the median bulk and tail effective draws per chain and
  second of sampling, the speed-up over one thread (when a one-thread
  run defines it), how many of its runs converged and how many failed;
  then the machine (CPU, cores, the load at the start and at the end,
  CmdStan) and the day it ran. A record that is not publishable says so
  and why. Every number is read off the record. The record is passed to
  the template beside the result, and `result` is not changed; a
  template of your own then also takes the parameter `benchmark`, the
  path to the record's `.rds`.

## Value

`output`, invisibly.

## Details

Renders the card of a
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
result to one HTML file that holds everything it shows: it loads
nothing, and can be read without a connection.

The card opens with the model, its version and the settings it was made
with, the verdict, the reason for it, and three facts: from how many
trials per person the model scores individuals, how many data sets were
simulated for the recovery, and the version of bmm. Below them are three
parts:

- *Checks at a glance*: one line per check, in groups: those that count
  for the verdict, those that are reported without changing it, and
  those that did not run or do not apply. A line unfolds to the check's
  criteria, each with its result and what was needed, to their exact
  wording, and to the numbers behind them.

- *Results by design*: every estimate of a population mean or a
  between-subject SD with its interval, beside the true value; how well
  each design measures individuals and detects correlations; how the
  results change with the design; and how the sampler worked, with the
  `benchmark` when one is given. A filter shows one parameter, number of
  subjects or number of trials.

- *How the check was run*: the plan, the sampler settings, the
  calibration's prior, the software and the machine, the model's own
  sections, the numbers that moved since the earlier result the run was
  compared with, and what "validated" means.

Without JavaScript the card has no filter and no charts. Its tables hold
the same numbers; of the calibration's curves it says whether they stay
in their range.

The card holds every interval of the recovery fits, so a very large plan
makes a large file: about 3 MB for twelve parameters, twelve designs and
80 replications of each.

The template prints no number of its own: every number on the card is
read off the result or, for the performance of the sampler, off the
`benchmark` record given to `render_card()`. It only formats them
(microseconds as milliseconds, counts of rows), so a card always
describes the run it was rendered from. Whole numbers and sampler
settings are printed in full, other numbers to three significant digits,
or to more where a label needs it. The designs and sampler settings on
the card are the plan's: arguments passed to
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
through `...` replace them in the run and are not on the card.

The reference the agreement stage compared with is named by the
`source`, `package`, `version`, `call` and `date` that
[`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
writes: a path under a home or temporary directory is replaced by its
file name, or by `<path>` when that has no extension. Another local path
can remain, such as one on a shared or external drive: look for it
before you publish the card. `result` and its file keep the five as they
are.

A result that
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
judged with another bmmtools than the one of the run has its
`judged_by`, and the card names that version beside the run's software.
It says under "What 'validated' means" what a judgement by another
version means, and under the verdict which headline the run was given,
when the result has its `run_headline`. A later build of the same
development version is named as such when its headline is not the run's.

## Requirements

The quarto R package and the Quarto CLI (<https://quarto.org>); both are
checked before anything is rendered.

## See also

[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md),
[`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md),
[`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md),
[`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md),
[`compare_validations()`](https://www.gfrischkorn.org/bmmtools/reference/compare_validations.md),
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md),
[`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md);
[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
for figures of a recovery grid.

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- validation_plan("ezdm", seed = 2026)
result <- run_validation(plan, "validation/ezdm")
render_card(result, "validation/ezdm/card.html")
} # }
```
