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
  the path to a `result.rds`. A template of your own gets the figures of
  the card when it declares `figures: ""` among its `params`; otherwise
  it is rendered without them. When figures were drawn, or ggplot2 is
  missing, `figures` is a list: `files`, the PNG file of each figure by
  name (`population`, `subject`, `convergence`) as a path relative to
  the document being rendered, and `needs`, `"ggplot2"` when it is
  missing and `""` otherwise. Without a recovery stage in the result, or
  when the figures could not be drawn, `figures` keeps the value the
  template declares.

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
  `result`. The card then gets a section "Performance": the benchmark's
  design and data rows, and per implementation its threads per chain,
  the median milliseconds per gradient in sampling and in warmup, the
  median bulk and tail effective draws per chain and second of sampling,
  the speed-up over one thread (when a one-thread run defines it), how
  many of its runs converged and how many failed; then the machine (CPU,
  cores, the load at the start and at the end, CmdStan) and the day it
  ran. A record that is not publishable says so and why. Every number is
  read off the record. The record is passed to the template beside the
  result, and `result` is not changed; a template of your own then also
  takes the parameter `benchmark`, the path to the record's `.rds`.

## Value

`output`, invisibly.

## Details

Renders the card of a
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
result to one self-contained HTML file: the headline verdict, the run
record and the plan, the verdict of every stage beside its criterion, a
section per stage in the order of the workflow (results, or why the
stage did not run), the model's own sections, and the numbers that moved
since the earlier result the run was compared with. With a `benchmark`,
a section "Performance" follows the computation stage.

With ggplot2 installed, the card shows three figures drawn by
[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
from the recovery stage of the result: the population and the subject
profiles in the recovery section, and the convergence tiles in the
computation section. A plan with no parameter that varies between
subjects has no subject profile. Without ggplot2 the card says that the
figures need it. A result without a recovery stage has no figures. If
drawing a figure fails, `render_card()` warns and renders the card
without the figures. They are not written beside `output`: they are
inside the HTML file. A template of your own gets the figures when it
declares the parameter `figures` (see `template`); otherwise it is
rendered without them.

The template prints no number of its own: every number on the card is
read off the result or, in the "Performance" section, off the
`benchmark` record given to `render_card()`. It only formats them
(microseconds as milliseconds, counts of rows), so a card always
describes the run it was rendered from. A result that
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
judged with another bmmtools than the one of the run has its
`judged_by`, and the card names that version beside the run's software.

## Requirements

The quarto R package and the Quarto CLI (<https://quarto.org>); both are
checked before anything is rendered.

## See also

[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md),
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md),
[`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md),
[`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md),
[`compare_validations()`](https://www.gfrischkorn.org/bmmtools/reference/compare_validations.md),
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md),
[`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md).

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- validation_plan("ezdm", seed = 2026)
result <- run_validation(plan, "validation/ezdm")
render_card(result, "validation/ezdm/card.html")
} # }
```
