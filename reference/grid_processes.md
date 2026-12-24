# Find, and optionally stop, the processes a grid or validation left

A run that is stopped from outside by `SIGTERM` or `SIGKILL` (a plain
`timeout`, a closed terminal, a scheduler's time limit) runs no R code
on its way out, so the workers it started and the Stan chains of the
cells that were running can outlive it. Every fitting call of
[`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
and
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
marks the processes it starts with an environment variable and writes
the mark into its run record; `grid_processes()` reads the marks from
the records in `dir` and lists the processes that still carry one.

## Usage

``` r
grid_processes(dir, kill = FALSE)
```

## Arguments

- dir:

  The directory of a
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  or a
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md).

- kill:

  `TRUE` stops the processes found. They are stopped even when the run
  that marked them is still going on in another session.

## Value

A tibble with one row per running process that carries a mark of `dir`:
`pid`, `ppid`, `name`, `process_mark` and `record`, the run record the
mark was read from (relative to `dir`). Invisibly when `kill = TRUE`,
after stopping them.

## Details

A run stopped by an interrupt (`Ctrl-C`, `SIGINT`, `timeout -s INT`)
stops its own processes before it returns, so prefer
`timeout -s INT -k <grace>` to a plain `timeout` as a time limit.

A process is found when the operating system lets this session read its
environment: R workers and the CmdStan executables your user started,
but not system binaries. The workers of a plan you set yourself
(`workers = "plan"`) were started before the mark and are not listed;
the chains they started for the run are. Needs the ps package.

## See also

[`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
("Workers in one session").

## Examples

``` r
if (FALSE) { # \dontrun{
grid_processes("fits/mixture2p")
grid_processes("fits/mixture2p", kill = TRUE)
} # }
```
