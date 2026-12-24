# The machine and package versions this session runs on

One row, meant for the runtime table of a study's parameter-recovery
page: what ran the fits, not what they estimated. Never errors — a
source it cannot read (no `/proc/cpuinfo`, no CmdStan installation,
`cmdstanr` not installed) degrades to `NA` rather than stopping the
call, because a runtime record is exactly the thing wanted after a run
that partly failed.

## Usage

``` r
run_info()
```

## Value

A one-row tibble: `r_version`, `platform`, `hostname`, `cores`
([`parallel::detectCores()`](https://rdrr.io/r/parallel/detectCores.html)),
`cpu_model`, `memory_gb`, the installed versions of bmm, brms, cmdstanr,
posterior and bmmtools (`bmm_version` and the others), `bmm_ref` (the
commit bmm was installed from, when it was installed from GitHub with
remotes or pak, otherwise `NA`), `cmdstan_version` (from
`cmdstanr::cmdstan_version()` when cmdstanr is installed and does not
error), and `timestamp`.

## Examples

``` r
run_info()
#> # A tibble: 1 × 14
#>   r_version platform      hostname cores cpu_model memory_gb bmm_version bmm_ref
#>   <chr>     <chr>         <chr>    <int> <chr>         <dbl> <chr>       <chr>  
#> 1 4.6.2     x86_64-pc-li… runnerv…     4 AMD EPYC…      15.6 1.4.2       1.4.2  
#> # ℹ 6 more variables: brms_version <chr>, cmdstanr_version <chr>,
#> #   posterior_version <chr>, bmmtools_version <chr>, cmdstan_version <chr>,
#> #   timestamp <dttm>
```
