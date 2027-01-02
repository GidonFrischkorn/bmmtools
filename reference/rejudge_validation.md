# Judge a stored validation result with the installed bmmtools

**\[experimental\]**

## Usage

``` r
rejudge_validation(result)
```

## Arguments

- result:

  A `bmmtools_validation`, its `result.rds`, or the directory it was run
  in.

## Value

The result, with the recomputed parts, `judged_by`, the version of
bmmtools that judged it (a string), and `run_headline`, the `headline`
the result had when it came from the run. Judging it again keeps that
first one. A result judged before by a bmmtools that did not keep it
gets no `run_headline`. The run's own version stays in
`run_info$bmmtools_version`; the card prints "Judged by bmmtools" with
`judged_by` when the two differ, and
[`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
writes it as `judged_by`. An error while judging is an error of
`rejudge_validation()`: no result is returned, so a stored result is
never replaced by a half-judged one.

## Details

Recomputes what a
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
result reads off its stages, with the criteria, defaults and guidance of
the bmmtools you have installed, and fits nothing. Use it after updating
bmmtools, so that a stored result and its card are judged as a new run
would judge them, without running a stage again.

Recomputed: `reference_trials`, `compared_cell` (the recovery cell the
agreement stage compared), `numbers`
([`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md)),
`guidance`
([`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md)),
`verdicts`
([`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md))
and `headline`. The plan is judged as
[`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md)
judges it: by its own `criteria`, `gating` and `reference_trials`, and
by the installed defaults for whatever it does not set. Kept as stored:
the plan, the run record (`run_info`), every stage's result and
`changes`, the comparison with the earlier result of the run.

The stage table (`stages`) is kept too, except for a stage that is
stored as `"not built"` and that the installed bmmtools has: its
`status` becomes `"not run"`, its `issue` `NA`, and its `reason` and
`message` say that the run had no such stage. Such a stage does not
enter the headline. To run it, make the plan again with
[`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md):
the stored plan still leaves the stage out.

Nothing is fitted, no bmm function is called, nothing in the run
directory is read but `result.rds` (when you pass its path or the
directory), and no file is written: save the returned result yourself,
where
[`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md)
and
[`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
can read it.

## See also

[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md),
[`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md),
[`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md).

## Examples

``` r
if (FALSE) { # \dontrun{
result <- rejudge_validation("validation/ezdm")
saveRDS(result, "validation/ezdm/result.rds")
render_card(result, "validation/ezdm/card.html")
} # }
```
