# Which varieties do participants prefer, and how sure are we?

**Status** tested-on-synthetic-data. The Python translation matches R to 1e-6 on the same data.
**Decision record** [ranking](../../decisions/ranking.md)
**Derived from** the ranking steps in [archive/groundnut-tanzania](../../archive/groundnut-tanzania/), [archive/nextgen-cassava](../../archive/nextgen-cassava/) and [ClimMob-analysis](https://github.com/AgrDataSci/ClimMob-analysis)

## Scientific question

Which varieties do participants prefer overall, how large are the differences, and how confident can we be in the order?

## Intended use

This is the core analysis of any tricot trial. Use it to report variety preference to breeders, seed systems and participants, and as the starting point for the other use cases.

It does not fit when preferences clearly differ between groups or environments. Run it first, then see the use cases on user groups and on climate.

## Input data

One row per participant in the ClimMob tricot format.

| Column | Content |
|---|---|
| `item_A`, `item_B`, `item_C` | names of the three varieties tested |
| `overall_pos`, `overall_neg` | best and worst variety, as A, B or C |

Rows with ties, missing values or letters other than A, B, C are dropped and counted.

In ClimMob data the column coded `overall` is not always the final overall preference. A project can hold only one `overall` code, so later overall rankings appear as `generalappreciation` or `generalpreference`. Use the most recent overall-type question as the default outcome, and report earlier ones as stage-specific results. Use `grownext` as the outcome only when no overall-type question exists. See "Which question is overall preference" in the [ranking decision record](../../decisions/ranking.md).

## Assumptions

- Participants are independent.
- Choices follow the Plackett-Luce model. The odds of preferring one variety over another do not depend on the third variety in the set.
- One worth per variety describes the whole population.
- The comparison network is connected. The workflow warns when it is not.

## Approach

1. Build rankings with `gosset::rank_tricot()` and report how many rows and participants per variety remain.
2. Check network connectivity.
3. Fit `PlackettLuce::PlackettLuce()`.
4. Compare it with a model where all varieties are equally preferred (likelihood-ratio test and McFadden R2).
5. Report log-worth relative to the check with quasi-standard errors from `qvcalc`. Quasi-SEs let any two varieties be compared, not only each variety against the check.
6. Report the probability that each variety beats the check (`gosset::reliability()`).
7. Resample participants 200 times and refit, to get the probability that each variety ranks first and within the top 3.

## Alternatives

- Mean ranks or win counts are fine for a quick look. They ignore which varieties each participant compared and are biased under incomplete block designs.
- Thurstonian (probit) models are under investigation and should not be treated as equivalent.
- Use Plackett-Luce trees or covariate models when worth depends on context.

## Interpretation

On the synthetic data (600 participants, 10 varieties, known worth), the model clearly rejects equal preference (McFadden R2 0.19, p < 0.001). Variety 01 has the highest log-worth (1.14, 95% interval 0.88 to 1.40) and beats the check with probability 0.76. It ranks first in 99.5% of the resamples. Varieties 01 and 03 are in the top 3 in at least 99% of resamples and Variety 02 in 84%. The fourth place is uncertain, so a recommendation should name a group of top varieties, not a strict order.

Worth is relative to the varieties in the trial. It is not yield, and it does not predict adoption or market share.

## Limitations

- A variety tested by few participants has wide intervals. Check the participants-per-variety table.
- A low McFadden R2 is normal for tricot data. It reflects noisy individual choices, not a wrong ranking.
- Ignoring real heterogeneity between groups or environments can produce an average that suits nobody.

## Files

- `script/helper/functions.R` holds the documented functions.
- `script/01-analysis.R` is the workflow. Open the `.Rproj` file and run it, or run `Rscript script/01-analysis.R` from this folder.
- `script/helper/simulate-data.R` simulates tricot data from a Plackett-Luce model with known worth.
- `tests/` holds the tests, run with `Rscript tests/run-tests.R`.

## In Python

The R script is the source of truth. `script/python/` translates it function by function with [pyPlackettLuce](https://github.com/AgrDataSci/pyPlackettLuce) and [pygosset](https://github.com/AgrDataSci/pygosset), the Python ports of PlackettLuce and gosset, for people and AI agents that cannot run R.

```sh
pip install -r ../../requirements-python.txt
pip install --no-deps -r ../../requirements-pygosset.txt
python3 script/python/01-analysis.py
python3 -m pytest tests/test_python_parity.py
```

- `script/python/functions.py` and `script/python/01-analysis.py` mirror `script/helper/functions.R` and `script/01-analysis.R`.
- The Python workflow reads `data/synthetic-tricot.csv`, which R writes, because NumPy cannot reproduce R's random numbers.
- `tests/make-reference.R` writes the R outputs to `tests/reference/`. `tests/test_python_parity.py` checks that Python gives the same worth table, intervals, probability of beating the check, model adequacy and data loss, to 1e-6.
- The bootstrap behind the probability of ranking first or in the top 3 uses NumPy draws. Its values differ from R within sampling error, and the test checks the same properties as the R test.
- A change goes into R first. Then run `Rscript tests/make-reference.R`, commit the reference files, and update the Python until the parity test passes. The R test fails while the committed reference is out of date.
