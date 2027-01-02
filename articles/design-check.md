# Is my design good enough?

You are planning a study. You have a model in mind, a rough idea of the
effect, and a few sample sizes you could afford.
[`design_check()`](https://www.gfrischkorn.org/bmmtools/reference/design_check.md)
tells you, before any data exist, how often each of these designs would
find the effect. It simulates a study from the values you expect, fits
the model to the simulated data with bmm, an R package for Bayesian
measurement models, and compares the result with the values that went
in. One simulated study and its fit are called a *replication*. The
check runs many replications of every design, and the rates it reports
are counts over them.

This article goes through one example: what you put in, what you get
out, how to read each number, which design to choose, and what the check
does not tell you.

## The example

People see a display and decide as fast as they can which of two answers
is right. Everyone does an easy and a hard version of the task. We
expect that people take up evidence more slowly in the hard version, and
that nothing else changes.

The EZ diffusion model, `ezdm()` in bmm, describes such a task with
three parameters. The drift rate `drift` says how fast a person gathers
evidence for the right answer. The boundary separation `bound` says how
much evidence they want before they respond. The non-decision time `ndt`
is the time in seconds that a response needs for everything else, such
as seeing the display and pressing the key. The model does not read
single trials: its data have one row per person and version of the task,
with the mean and the variance of the response times in seconds, the
number of correct responses and the number of trials.

The question is how many people to test: 20, 50 or 100, if each of them
does 50 trials of each version.

## What you put in

``` r

library(bmmtools)

x <- design_check(
  bmm::ezdm(
    mean_rt = "mean_rt", var_rt = "var_rt",
    n_upper = "n_upper", n_trials = "n_trials"
  ),
  pars = list(drift = c(easy = 1.5, hard = 1.3), bound = 1, ndt = 0.3),
  n_subjects = c(20, 50, 100), n_trials = 50,
  sds = c(drift = 0.3, bound = 0.2, ndt = 0.2),
  effect_sds = c(drift = 0.15, bound = 0.1, ndt = 0.1),
  reps = 50, dir = fits_dir, seed = 2718,
  chains = 4, iter = 2000, warmup = 1000, cores = 4,
  backend = "cmdstanr", refresh = 0, silent = 2
)
```

**The model.** `ezdm()` takes the names of the four data columns. There
are no data yet, so choose any names. The simulated data get the same
ones.

**The values you expect.** `pars` holds one entry per parameter. `drift`
has two named values, and the names define the *conditions*, `easy` and
`hard`. A condition is a version of the task that every subject does.
The first one is the *reference*. The *effect* is the value in the other
condition minus the value in the reference, here 1.3 minus 1.5. `bound`
and `ndt` have one value, which holds in both conditions, so their true
effect is 0. To see how large the effect on `drift` is, turn it into
accuracy: by the equations of the model, a person with these values is
right on 82 % of the easy and on 79 % of the hard trials. That is a
small effect.

**The designs.** `n_subjects` and `n_trials` list the sizes to compare.
Every number of subjects is combined with every number of trials, and
each combination is a *design*. Here there are three. `n_trials` counts
the trials in one condition, so each person does 100.

**How much people differ.** `sds` is the standard deviation (SD) between
people in the reference condition, and `effect_sds` is the SD between
people in the size of their effect. Both are on the *link scale*, the
scale on which the model estimates a parameter. In this model `drift` is
estimated as it is, and `bound` and `ndt` as logarithms. An SD of 0.2 on
the log scale means that people typically differ from the average by
about 20 %. If you have data from a similar task, fit the same model to
them and take the SDs from there.

**The run.** `reps` is the number of replications per design. `dir` is a
folder of your choice, and `fits_dir` holds its path. Every fit is saved
there, so an interrupted check goes on where it stopped. With the same
`seed` you get the same simulated data again. The other arguments are
settings of the sampler, the algorithm that fits the model. It makes
four separate runs, called *chains*, of 2000 steps each, called
*iterations*, at the same time on four processor cores. You can keep
these settings as they are.

## What you get out

Printing `x` gives a report in blocks. The first two repeat what you put
in.

    Design check of a <ezdm_3par> model, full sampling
    Subjects: 20, 50, 100; trials per condition: 50 (per subject: 100)
    Conditions: easy (reference), hard
    Replications: 50; fits converged: 148 of 150
    Priors: bmm's defaults; on the condition effects drift normal(0,0.5), bound normal(0,0.5), ndt normal(0,0.3)

    Values (natural, then link scale):
      drift in easy: 1.500 -> identity 1.500
      drift in hard: 1.300 -> identity 1.300
      bound in easy: 1.000 -> log 0.000
      bound in hard: 1.000 -> log 0.000
      ndt in easy: 0.300 -> log -1.204
      ndt in hard: 0.300 -> log -1.204
    Between-subject SDs on the link scale, with the subjects' 10th to 90th percentile:
      drift 0.30: 1.116 to 1.884
      bound 0.20: 0.774 to 1.292
      ndt 0.20: 0.232 to 0.388
    Effect SDs on the link scale, with the subjects' effects at the 10th and 90th percentile around the population effect:
      drift 0.15: population effect -0.19 to +0.19
      bound 0.10: population effect -0.13 to +0.13
      ndt 0.10: population effect -0.13 to +0.13

Use this part to check that the simulated people look like the ones you
expect to test. With an SD of 0.3, the middle 80 % of people have a
drift rate between 1.1 and 1.9 in the easy condition. The last lines do
the same for the effects, as a distance from the average effect. For
`drift` that average is -0.2, and population effect -0.19 to +0.19 means
that the middle 80 % of people have an effect up to 0.19 below or above
it, which is from -0.39 to -0.01.

A fit counts as *converged* when it passes bmmtools’ checks on the
sampler (see
[`?check_convergence`](https://www.gfrischkorn.org/bmmtools/reference/check_convergence.md)).
Here 148 of 150 did. The two others, both with 100 subjects, are left
out of the rates below, so the rates of that design are counts out of
48.

The line on priors names the prior on each effect. It is centred on 0
and pulls the estimate of an effect towards 0, so the rates hold for
this prior. If you plan to analyse your data with other priors, give
them to
[`design_check()`](https://www.gfrischkorn.org/bmmtools/reference/design_check.md)
as `prior`.

## Is the effect found?

    Effects (detected: the interval excludes 0):
      drift: hard - easy, 1.500 -> 1.300, identity scale -0.200
        20 subjects x 50 trials: detected 0.30 [0.19, 0.44], sign recovered 0.98 [0.90, 1.00], interval width 0.44
        50 subjects x 50 trials: detected 0.80 [0.67, 0.89], sign recovered 1.00 [0.93, 1.00], interval width 0.28
        100 subjects x 50 trials: detected 1.00 [0.93, 1.00], sign recovered 1.00 [0.93, 1.00], interval width 0.19

Take the first line, 20 subjects. Each fit gives an estimate of the
effect and a 95 % interval around it. The effect is *detected* when this
interval does not contain 0. That happened in 15 of 50 replications, a
rate of 0.30.

The bracket after the rate, 0.19 to 0.44, says how far the rate can be
trusted. It is a 95 % interval for the true detection rate of this
design, computed by Wilson’s method. A few more or fewer hits would have
been no surprise, and the bracket shows the true rates that fit the
count. The more replications you run, the narrower it gets.

The other two numbers describe the estimate itself. *Sign recovered* is
the share of replications in which the estimate points in the right
direction, here below 0. *Interval width* is the average width of the 95
% interval of the effect, on the link scale. It shows why the small
design misses the effect so often. With 20 subjects the interval reaches
about 0.22 to each side of the estimate, which is more than the effect
of 0.2 itself. With 100 subjects it reaches about 0.09.

Now compare the designs. Suppose your target is to find a true effect in
at least 80 % of studies, a detection rate of 0.80.

- **20 subjects are too few.** Even the upper end of the bracket, 0.44,
  is far below the target. The estimate points in the right direction in
  49 of 50 replications, and still 35 of the 50 studies would have ended
  without a clear answer.
- **50 subjects are a maybe.** The rate is 0.80, but the bracket runs
  from 0.67 to 0.89. The true rate could be on either side of the
  target.
- **100 subjects are enough for this effect.** The effect was found in
  all 48 replications, and even the lower end of the bracket, 0.93, is
  above the target.

In `x` itself, and in some blocks below, this effect is called
`drift_condition1`. The first part is the parameter. `_condition1`
stands for the first condition after the reference, here `hard`,
compared with the reference. With a third condition there would also be
a `drift_condition2`.

## What about effects that are not there?

    No true effect (detected is the false-positive rate):
      bound: hard - easy, 1.000 -> 1.000, log scale 0.000
        20 subjects x 50 trials: false-positive rate 0.06 [0.02, 0.16]
        50 subjects x 50 trials: false-positive rate 0.08 [0.03, 0.19]
        100 subjects x 50 trials: false-positive rate 0.08 [0.03, 0.20]
      ndt: hard - easy, 0.300 -> 0.300, log scale 0.000
        20 subjects x 50 trials: false-positive rate 0.08 [0.03, 0.19]
        50 subjects x 50 trials: false-positive rate 0.12 [0.06, 0.24]
        100 subjects x 50 trials: false-positive rate 0.06 [0.02, 0.17]

`bound` and `ndt` are the same in both conditions. An effect that the
fit finds there is wrong, so the rate is called a *false-positive rate*.
A 95 % interval that keeps its promise misses a true effect of 0 in 5 %
of studies. That would be 2 or 3 of 50 replications in every line.

Here every line has 3 to 6. Over the six lines it is 24 of 296, or 8 %,
so false positives came up somewhat more often than promised. One
bracket, for `ndt` with 50 subjects, starts just above 0.05. But the 296
intervals count for less than they seem: every fit gives two of them,
and these two are not independent. Counted per fit, chance alone could
still give this result. The six brackets overlap, so it is no reason to
prefer one design over another. If your study depends on a claim that
`bound` or `ndt` changes, run more replications before you rely on these
rates.

## How well is each person measured?

This block matters if you want to compare people, for instance to relate
their drift rates to a score from another test. If only the average
effect matters to you, you can skip it.

    Individual differences (r between true and estimated subject values, reliability):
      drift:
        20 subjects x 50 trials: r 0.78 [0.75, 0.81], reliability 0.59
        50 subjects x 50 trials: r 0.78 [0.76, 0.79], reliability 0.60
        100 subjects x 50 trials: r 0.78 [0.77, 0.79], reliability 0.60
      drift_condition1:
        20 subjects x 50 trials: r 0.35 [0.29, 0.41], reliability 0.15
        50 subjects x 50 trials: r 0.35 [0.31, 0.38], reliability 0.14
        100 subjects x 50 trials: r 0.38 [0.36, 0.41], reliability 0.15
      bound:
        20 subjects x 50 trials: r 0.93 [0.91, 0.93], reliability 0.85
        50 subjects x 50 trials: r 0.93 [0.92, 0.93], reliability 0.85
        100 subjects x 50 trials: r 0.92 [0.92, 0.93], reliability 0.85
      bound_condition1:
        20 subjects x 50 trials: r 0.67 [0.63, 0.70], reliability 0.43
        50 subjects x 50 trials: r 0.66 [0.63, 0.68], reliability 0.43
        100 subjects x 50 trials: r 0.66 [0.65, 0.68], reliability 0.44
      ndt:
        20 subjects x 50 trials: r 0.92 [0.91, 0.93], reliability 0.83
        50 subjects x 50 trials: r 0.93 [0.92, 0.93], reliability 0.84
        100 subjects x 50 trials: r 0.93 [0.92, 0.93], reliability 0.85
      ndt_condition1:
        20 subjects x 50 trials: r 0.72 [0.68, 0.75], reliability 0.50
        50 subjects x 50 trials: r 0.67 [0.65, 0.70], reliability 0.45
        100 subjects x 50 trials: r 0.69 [0.67, 0.70], reliability 0.47

In a simulation every person has a true value, and the fit gives an
estimate of it. `r` is the correlation between the two across the people
of a study, averaged over the replications. At 1 the estimates would put
everyone in the right place, and at 0 they would say nothing about who
is high and who is low. `reliability` is the average of the squared
correlation. It differs a little from the square of the printed `r`,
because the two are averaged differently. Terms without an ending are
the values in the reference condition, and terms ending in `_condition1`
are each person’s own effect.

People’s drift rates are recovered with an average `r` of 0.78. Their
own effects on `drift` are recovered much worse, with an average between
0.35 and 0.38. So a design can find the average effect every time and
still say little about who has a large effect and who a small one.

The bracket after `r` is a 95 % interval for this average, and more
replications make it narrower. It does not show what you will get,
because you will run one study. That depends on how `r` varies between
replications. The middle 90 % of them had these values:

| subjects | `r` of `drift` in one study | `r` of `drift_condition1` in one study |
|---:|---:|---:|
| 20 | 0.59 to 0.90 | -0.03 to 0.61 |
| 50 | 0.68 to 0.85 | 0.11 to 0.57 |
| 100 | 0.70 to 0.84 | 0.26 to 0.48 |

With 20 subjects, a single study may hardly recover people’s own effects
at all. More people make the `r` of your one study less a matter of
luck, but they do not raise its average, which is 0.78 for `drift` in
all three designs. More trials per person raise it. The article on
[recovering the EZ diffusion
model](https://www.gfrischkorn.org/bmmtools/articles/recovery-ezdm.md)
shows this for a task with one condition and 30, 100 or 300 trials per
person, where our people do 50 in each of two conditions. To see it for
your own study, give `n_trials` several values.

## Are the average values estimated correctly?

    Parameters (population values):
      drift:
        20 subjects x 50 trials: bias -0.020, coverage 1.00 [0.93, 1.00], interval width 0.41
        50 subjects x 50 trials: bias -0.017, coverage 0.96 [0.87, 0.99], interval width 0.25
        100 subjects x 50 trials: bias -0.004, coverage 0.98 [0.89, 1.00], interval width 0.18
      bound:
        20 subjects x 50 trials: bias 0.008, coverage 0.96 [0.87, 0.99], interval width 0.21
        50 subjects x 50 trials: bias 0.006, coverage 0.92 [0.81, 0.97], interval width 0.13
        100 subjects x 50 trials: bias 0.000, coverage 0.98 [0.89, 1.00], interval width 0.09
      ndt:
        20 subjects x 50 trials: bias -0.002, coverage 0.96 [0.87, 0.99], interval width 0.06
        50 subjects x 50 trials: bias -0.001, coverage 1.00 [0.93, 1.00], interval width 0.04
        100 subjects x 50 trials: bias 0.000, coverage 1.00 [0.93, 1.00], interval width 0.03

The last block is about the average person in the reference condition,
in the units you used in `pars`. `bias` is how far the estimate is from
the true value on average, and here it is small beside the width of the
interval. `coverage` is the share of replications whose 95 % interval
contains the true value, so it should be close to 0.95. Here it lies
between 0.92 and 1.00, and every bracket contains 0.95. If a bracket lay
entirely below 0.95, the intervals would miss the true value too often,
and you should find out why before you trust the detection rates.

## The picture

``` r

converged <- x[x$converged %in% TRUE, ]
plot(converged)
```

![Three panels with the detection rate of the effects on drift, bound
and ndt against the number of subjects, each with a vertical bar for its
95 % interval. For drift the rate rises from 0.30 with 20 subjects over
0.80 with 50 to 1.00 with 100. For bound and ndt, which have no true
effect, it stays between 0.06 and
0.12.](design-check_files/figure-html/plot-1.png)

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws the
detection rates with their brackets. The panel on the left is the effect
that exists. The other two show the false-positive rates. The number of
subjects is on a log scale, where every doubling is equally wide. The
first line of code keeps the converged fits, so that the picture shows
the numbers of the report. `plot(x)` would count every fit.

## Which design do you choose?

[`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md)
turns the rates into a decision for a target that you set. The result
`x` is a table with one row for every estimated term of every fit. Its
column `level` says what a row is about, and `"effect"` stands for the
effect of a condition. Take the rows of the effect you care about, and
ask for a detection rate of at least 0.8:

``` r

# the rows of the drift effect, from the fits that converged
drift_effect <- x[
  x$level == "effect" & x$term == "drift_condition1" &
    x$converged %in% TRUE,
]
smallest_design(
  drift_effect,
  target = c(detected = 0.8), along = "n_subjects", by = NULL
)
#> <bmmtools_smallest_design>
#> drift_condition1 (effect), detected >= 0.8: met from n_subjects = 100.
```

`along` names the size to keep small, and `by = NULL` says that nothing
else differs between the designs. The answer is 100 subjects.

Why not 50, where the rate is 0.80 as well? Because
[`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md)
asks for the lower end of the bracket to reach the target. If the true
rate of a design is 0.80, a check with 50 replications will usually find
the effect in anything from 34 to 45 of them. A count of 40 can
therefore come from a design that misses the target by a good margin, or
from one that beats it.

If 100 subjects are more than you can afford, you have two ways to go
on:

- **Try sizes in between.** This check did not try 60 or 80 subjects.
  Run it again with these numbers in `n_subjects` and a new folder in
  `dir`.
- **Run more replications.** With the same `dir` and a larger `reps`,
  only the new ones are fitted, and the brackets get narrower. That can
  settle whether 50 subjects reach the target. If the true rate is very
  close to the target, it will stay open, and the larger design is the
  safer choice.

## How long does it take, and how much disk space?

This example took 56 minutes from start to end. Of these, 47 were spent
on the 150 fits, one after the other. The rest went into everything
around the fits, such as compiling the model and scoring the results. A
fit took 7 seconds on average with 20 subjects, 16 with 50 and 33 with
100. Your computer and your model can be much slower. After the first
replication of every design,
[`design_check()`](https://www.gfrischkorn.org/bmmtools/reference/design_check.md)
prints the time it took and an estimate for the rest. Read that message
before you settle on the number of replications.

The saved fits take up 1.7 GB in `dir`. Time and disk space both grow
with the number of fits, so 500 replications per design would need ten
times as much: about 9 hours and 17 GB.

## What the check does not tell you

- **Whether your values are right.** The rates hold for the values in
  `pars`, `sds` and `effect_sds`. If the true effect is smaller than you
  think, the design finds it less often. Run a second check with the
  smallest effect you would still care about.
- **How real data behave.** The simulated data come from the same model
  that is fitted to them. Real people lose attention, guess, or drop
  out, and the check knows nothing of that.
- **What another rule would find.** *Detected* means that the 95 %
  interval does not contain 0. If you plan to decide in another way, for
  instance with a Bayes factor, these rates do not apply.

## Reproducing the example

[`vignettes/articles/precompute/design-check.R`](https://github.com/GidonFrischkorn/bmmtools/blob/main/vignettes/articles/precompute/design-check.R)
runs the check and writes the results that this page reads, to
`vignettes/articles/assets/design-check.rds`. It also says why each
value was chosen. It needs bmm, brms, cmdstanr, CmdStan and devtools,
and a copy of the bmmtools source. Run it from the package’s root folder
with `Rscript vignettes/articles/precompute/design-check.R`.

## Session information

The results were produced with R 4.6.1, bmmtools 0.3.1.9000, bmm 1.4.2,
brms 2.24.1, cmdstanr 0.9.0, CmdStan 2.40.0.
