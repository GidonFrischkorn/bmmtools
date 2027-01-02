# Validation cards

A validation card reports checks of one measurement model. Such a model
describes responses in a task with a few parameters, such as how strong
a memory is. The checks simulate data from known parameter values and
ask whether the fitted model gives back what went in.

A validation plan sets the simulated study designs (numbers of
participants and trials), the true values and the criteria, the bars
that numbers must meet. The calibration check tests whether the stated
uncertainty is right. The table lists it as “Implementation (SBC)”,
after its method, simulation-based calibration. It can run under priors
(assumptions about parameters before seeing data) of its own; the
recovery check, which compares estimates with true values, uses bmm’s
default priors.

A card opens with the verdict and its reason. Each check unfolds to its
criteria and numbers; checks that count for the verdict come first. A
filter narrows the results to one parameter or study size.

**Validated** means that every check that counts for the verdict met its
criteria. A plan has a version and a hash (a code that identifies its
content). It can leave a criterion, or which checks count, open. The
bmmtools version that judges the result fills these in and decides how
each criterion is computed, so a later version can give the same run
another verdict. The card then gives both, if kept, and the table names
the later version (“judged by”), or says “judged again” when it is a
later build of the same development version. So *validated* holds for
the named plan and judging version only.

**Not validated** means that the run finished and a check that counts
did not meet a criterion. It does not speak against every use of the
model.

*Incomplete* means that a required check that applies to the model has
no result for this plan. *Not judged* means that no criterion of a check
that counts failed, but at least one could not be evaluated. A validated
card can hold criteria that were not evaluated, in checks that do not
count.

A model can have more than one card. A card named `bmmtools_<model>` ran
the plan that bmmtools ships for the model. The other cards ran plans
that bmm uses to check its models before a release. The two plans differ
in their true values, priors and sampler settings, and the runs can
differ in the version of bmm. So one card of a model can be validated
and the other not, and neither replaces the other.

All data behind a card are simulated, so it does not show that the model
describes how people behave.

| Card | Model | Verdict | bmm | bmmtools | Run finished | Links |
|:---|:---|:---|:---|:---|:---|:---|
| `bmmtools_ezdm` | ezdm | validated at plan 0.2.0 (hash b9cd0863) | 1.4.1 | 0.3.0, judged by 0.3.1.9000 | 2026-10-28 | [page](https://www.gfrischkorn.org/bmmtools/cards/bmmtools_ezdm.md), [JSON](https://www.gfrischkorn.org/bmmtools/cards/bmmtools_ezdm.json) |
| `bmmtools_mixture2p` | mixture2p | complete, not validated (stages Implementation (SBC)) | 1.4.1 | 0.3.0, judged by 0.3.1.9000 | 2026-10-28 | [page](https://www.gfrischkorn.org/bmmtools/cards/bmmtools_mixture2p.md), [JSON](https://www.gfrischkorn.org/bmmtools/cards/bmmtools_mixture2p.json) |

## Cards of development builds of bmm

These cards were run with a version of bmm that was not released, so a
released bmm can behave differently.

| Card | Model | Verdict | bmm | bmmtools | Run finished | Links |
|:---|:---|:---|:---|:---|:---|:---|
| `mixture2p` | mixture2p | validated at plan 0.1.0 (hash 932784a4) | 1.4.2.9000 (002c4b0) | 0.3.1, judged by 0.3.1.9000 | 2026-12-01 | [page](https://www.gfrischkorn.org/bmmtools/cards/develop/mixture2p.md), [JSON](https://www.gfrischkorn.org/bmmtools/cards/develop/mixture2p.json) |
