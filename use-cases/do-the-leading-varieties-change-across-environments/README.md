# Do the leading varieties change across environments?

**Status** tested-on-synthetic-data. The Python translation in `script/python/` matches R on the same data, except the tree tested on the top set, which is R only. The okra example runs in R on public trials of tricot-data.
**Decision record** [G x E among the leading varieties](../../decisions/gxe-among-leaders.md), with [climate and environment](../../decisions/climate-environment.md) and [ranking](../../decisions/ranking.md)
**Derived from** the analysis of the amaranth and okra tricot trials of the World Vegetable Center in AgrDataSci/opportunity-crops-environment (scripts 09 and 13, private until the paper is out), after a question by Jacob van Etten on G x E among the first two or three genotypes

## Scientific question

Do the varieties a programme would recommend change places between environments? A test of genotype by environment interaction (G x E) over all varieties asks whether any variety moves. This use case asks whether the first two, three or more do.

## Intended use

- After a multi-environment tricot trial, when the recommendation depends on which variety leads, by season, site, agroclimatic zone or climate cluster.
- Beside the test over all varieties, never in place of it. A change among the other varieties matters for the next selection cycle even when the leaders hold.
- Not to define the environments. Set them first, from climate data or the design, before looking at the rankings (see [how-does-climate-shape-performance](../how-does-climate-shape-performance/)).

## Input data

- Rankings in long format, one row per participant, trait and item, with `id`, `trial`, `environment`, `trait`, `item` and `rank` (1 best, 0 or missing for not ranked).
- A participant table with `id`, `trial`, `environment` and the covariates for the tree.
- Harmonised variety names across trials. A variety must be ranked in every environment to enter the top set.
- When a trait was ranked at several moments, choose the moment by trait and observer, and keep one per trial.

## Assumptions

- Environments are fixed before the analysis. Each participant belongs to one.
- The top set of the pooled model stands for what a programme would recommend. Its size k is set before testing.
- Participants are independent. Rankings of one participant across traits are not, which the permutation handles.

## Approach

1. **Check the design.** Count participants by trial and environment. A trial that sits in one environment cannot be told apart from it.
2. **Fix the top set.** `top_set()` takes the first k varieties of one Plackett-Luce model of all rankings, among those ranked everywhere. `leaders()` takes the leader of each environment with the pooled leader, a set that depends on the environments.
3. **Test the top set.** `top_set_test()` compares a model in which the top set has one worth for all environments and every other variety one worth per environment against one model per environment. G x E among the other varieties is in both models and does not enter the deviance. Degrees of freedom are (k - 1) x (environments - 1).
4. **Choose the P-value by design.** One ranking per participant and a fixed set, chi-squared, with Holm across traits. Several traits per participant, or the leaders rule, permutations of environment labels among participants, freely or within trials (`strata_by_id`). The leaders rule chooses its set again in every permutation. Permutations compare chi-squared P-values, not deviances, because the degrees of freedom can change between permutations.
5. **Run the broad test beside it.** `all_varieties_test()` with the same permutations.
6. **Show the order.** `leaders_by_environment()` gives the log-worth of the top set in each environment, relative to its first variety, and the probability that a participant prefers one leader to another.
7. **Tree on the top set.** `top_set_tree()` fits `pltree()` with `parm` set to the top set and the reference outside it, so a split means the leaders change places along that covariate. The usual tree, tested on all varieties, runs beside it.
8. **Power on the design.** `power_top_set()` simulates rankings on the varieties each participant received, with G x E of standard deviation tau given to the first `k_true` varieties only, and tests top sets of two, three and five and all varieties on each. `k_true = 0` gives the size.

## Alternatives

- The test over all varieties alone, when the question is any G x E.
- A Bayesian hierarchical Plackett-Luce model with the size of G x E as a standard deviation, overall or among the top set. Not in this use case, since the ports lack the approximation it needs.
- A top-k model of the first choice only, which drops the second and third ranks.
- A factor-analytic mixed model of measured traits across many environments.

## Interpretation

- A small P-value for the top set says the leaders change order between environments. The table of step 6 says where and by how much.
- A small P-value for all varieties with a large one for the top set says the change lies below the leaders.
- A large P-value for the top set is no evidence that the leaders keep their order. Read it with the power simulation.

## Worked example, synthetic data

`script/01-analysis.R` on 900 simulated participants in three trials spanning three environments, in which Variety 01 and Variety 02 swap places in E3. Run with R 4.5.3, PlackettLuce 0.4.5, 99 permutations and 40 simulations, on 2026-12-21.

- The pooled model puts Variety 02 first and Variety 01 second, and both are ranked in every environment.
- For overall preference the first two change places (P = 0.028, df 2) while the test over all varieties does not detect it (P = 0.11, df 20). The swap is diluted among ten varieties that do not move. Germination and yield, with the same swap, give P < 0.001 for the first two and P = 0.006 and P < 0.001 over all varieties.
- With the three traits together, 2,700 rankings of 900 participants, the first two change places under free permutation and within trials (P = 0.01, the floor of 99 permutations).
- In E1 and E2 Variety 01 leads Variety 02 (log-worth 0.19 and 0.07 above it). In E3 Variety 02 leads by 0.69.
- The tree tested on the first two splits on rainfall (P < 0.001), and farm size, unrelated to the environment, does not enter.
- Power with tau = 0.5 given only to the first two varieties was 0.58 for a test of the first two, 0.73 for the first three, 0.78 for the first five and 0.70 for all varieties, from 40 simulations. With no G x E, 8 of 40 simulations rejected for the first two, a share that 200 simulations with the Python translation put at 0.05 (0.055, 0.055 and 0.045 for the other tests).
- Scenario `others`, tested in `tests/`, moves only the five weakest varieties. The first two then show no change and the test over all varieties detects it.

## Worked example, okra in Benin and Mali

`script/02-okra-example.R` on four farmer-managed okra tricot trials of the World Vegetable Center (tricot-data, CC0 1.0, https://doi.org/10.5281/zenodo.17112491), with germination, plant survival and vigour at the vegetative stage. Environments are country by season of planting (see `data/README.md`). Run with R 4.5.3, PlackettLuce 0.4.5, 199 permutations and 40 simulations, on 2026-12-21.

- 911 sites, 450 planted in the Benin dry season, 67 in the Benin rainy season, 228 in the Mali dry season and 166 in the Mali rainy season. Six varieties were ranked in all four (AVOK1501, Batoumambe, C101, Konni, Sassilon and TZSMN86). Each rainy season comes almost whole from one trial (`output/okra-design.csv`).
- **Plant survival.** The first two, AVOK1501 and Konni, change places (chi-squared P = 0.005, Holm 0.015, df 3, 798 sites; permutation P = 0.005 among all sites and 0.05 within trials). AVOK1501 leads the first three in the rainy season of both countries and comes third in both dry seasons, where Konni and Batoumambe are 0.03 to 0.29 log-worth above it. The test over all varieties also detects G x E (P = 0.002).
- **Germination.** The first two, TZSMN86 and Batoumambe, keep their order (P = 0.41). The first three change (Holm P = 0.044, permutation P = 0.05), because AVOK1501 rises to first in both rainy seasons. The test over all varieties gives P = 0.064 (permutation 0.105).
- **Vigour.** No change detected among the first two (P = 0.62), the first three (P = 0.31) or all varieties (P = 0.13).
- **The three traits together.** The first two of the pooled model, Batoumambe and AVOK1501, change places (permutation P = 0.02 among all sites and 0.015 within trials, 199 permutations). The test over all varieties gives P = 0.035.
- **Power** on the design of plant survival, with tau = 0.3 given only to the first two varieties, was 0.48 for a test of the first two, 0.63 for the first three, 0.55 for the first five and 0.63 for all varieties. With no G x E the tests rejected in 0 to 3 of 40 simulations. A test of the first two is not more sensitive to a change between them than broader tests.
- **Reading.** Among the okra varieties ranked everywhere, the one that establishes best in the rainy season is not the one that does in the dry season. AVOK1501 is a candidate for rainy-season planting and the order of the leaders in the dry season is close. The rainy seasons are small in Benin and come from one trial per country, so season, country and trial cannot be fully separated, and the permutation within trials can only move Benin sites between the seasons of one trial. A study would define environments from climate at each site, as the paper these scripts come from did.

## Limitations

- With two or three varieties the test has little power, often less than the test over all varieties even when G x E lies only among the leaders, because leaders are close and the data misidentify them.
- Environments that coincide with trials carry trial effects. Permutation within trials holds them only where trials span environments.
- Choosing k or the environments after seeing the results invalidates the P-values.
- Forty simulations give power within about plus or minus 0.15. Use 200 or more before a decision.
- The tree depends on row order when a covariate has few distinct values (see the decision record). Refit in random row orders before reporting a split.
- Rankings say which variety participants prefer, not which they would adopt.

## Files

- `script/helper/functions.R`, the documented functions.
- `script/helper/simulate-data.R`, synthetic data with three scenarios, `leaders`, `others` and `none`.
- `script/helper/prepare-okra-data.R`, builds `data/okra-*.csv` from tricot-data.
- `script/01-analysis.R`, the workflow on synthetic data. Open the `.Rproj` file and run it, or run `Rscript script/01-analysis.R` from this folder.
- `script/02-okra-example.R`, the okra example.
- `tests/`, the tests, run with `Rscript tests/run-tests.R`.

## In Python

The R script is the source of truth. `script/python/` translates it function by function with [pyPlackettLuce](https://github.com/AgrDataSci/pyPlackettLuce), for people and AI agents that cannot run R.

```sh
pip install -r ../../requirements-python.txt
pip install --no-deps -r ../../requirements-pygosset.txt
python3 script/python/01-analysis.py
python3 -m pytest tests/test_python_parity.py
```

- `script/python/functions.py` and `script/python/01-analysis.py` mirror the R functions and workflow. The Python workflow reads `data/example-*.csv`, which `tests/make-reference.R` writes, because NumPy cannot reproduce R's random numbers.
- `tests/test_python_parity.py` checks that Python gives the same candidates, top sets and leaders, deviances, degrees of freedom, chi-squared and permutation P-values, order of the leaders, tree over all varieties and power as R, to 1e-6.
- Permutations and simulations take NumPy draws by default, so permutation P-values and power differ from R within sampling error. The functions accept `perms` and `simulated`, and the parity test passes them the ones R drew.
- The tree tested on the top set is R only. pyPlackettLuce 0.4.5.0 accepts `parm` in `pltree()` and ignores it, so the tree would silently be the tree over all varieties. `top_set_tree()` raises an error when given a top set. Run it in R, or report that it was not run.
- The okra example has no Python script. The functions it calls are all translated except the tree, which it does not use.
- A change goes into R first. Then run `Rscript tests/make-reference.R`, commit the reference files, and update the Python until the parity test passes.

## References

See `references.bib`. Turner et al. (2020) for PlackettLuce, Zeileis et al. (2008) for model-based recursive partitioning, Holm (1979) for the adjustment, and tricot-data for the okra trials.
