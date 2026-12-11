# Do on-farm and on-station results agree?

**Status** tested-on-synthetic-data. The Python translation matches R on the same data.
**Decision record** [genetic gain and station/farm comparisons](../../decisions/genetic-gain.md)
**Domain leads** Joost van Heerwaarden and Hugo Dorado-Betancourt (Wageningen University)
**Derived from** [archive/wageningen-genetic-gain-cassava](../../archive/wageningen-genetic-gain-cassava/), [archive/wageningen-genetic-gain-groundnut](../../archive/wageningen-genetic-gain-groundnut/), [archive/potato-kang-et-al](../../archive/potato-kang-et-al/)

## Scientific question

Are the genotypes that perform best on station the ones farmers prefer on their farms, and how reliable is each source of information?

## Intended use

Use it to judge whether station selection is a good proxy for farmer preference, where on-farm testing adds information, and how many participants an on-farm trial needs for a reliable ranking.

It does not estimate genetic parameters from the rankings themselves. For heritability and variance components from tricot rankings, use the two-step approach of Dorado-Betancourt et al. (2026), developed by Hugo Dorado-Betancourt and Joost van Heerwaarden, with its code at [hdorado/tricot-ranking-analysis](https://github.com/hdorado/tricot-ranking-analysis). This use case compares that kind of on-farm information with station results.

## Input data

- Station trials, one row per plot, with `yield` (or another trait), `genotype`, `location` and `rep`, in a randomized complete block design within locations.
- tricot rankings of overall preference for the same genotypes.

Genotype names must be harmonized between the two sources. The workflow warns about genotypes that appear in only one.

## Assumptions

- Station data follow an RCBD within each location.
- Entry-mean heritability uses the number of locations and the mean replicates per location, both counted from the factors used in the model.
- On-farm participants are independent.

## Approach

1. Fit `yield ~ location + (1 | location:rep) + (1 | genotype) + (1 | genotype:location)` with `lme4::lmer`.
2. Compute entry-mean H2 = Vg / (Vg + Vgl / L + Ve / (L r)) and genotype BLUPs.
3. Fit a Plackett-Luce model to the on-farm rankings and centre the log-worth on its mean.
4. Estimate the reliability of the on-farm ranking. Split participants into random halves 50 times, correlate the two log-worth vectors and apply the Spearman-Brown correction. This is the reliability of the preference estimate, not a heritability.
5. Compute the Spearman correlation between station BLUPs and on-farm log-worth, with a bootstrap interval over genotypes, and the overlap of the top 5 genotypes from each source.

## What changed from the archived scripts

The archived cassava heritability script counts locations from a different column (`state`) than the one in the model (`Zone`). This version counts locations and replicates from the same factors used in the model, so the H2 denominator matches the variance components.

## Alternatives

- Generalized (Cullis) heritability from the prediction error variance, for unbalanced station data.
- Two-step estimation of on-farm genetic parameters from rankings (Dorado-Betancourt et al. 2026). Plackett-Luce or Thurstonian genotype means and variances per trial enter weighted mixed models, which gives on-farm heritability on the same footing as station heritability. This is the method to use when the question is the genetic signal in on-farm rankings.
- A genetic correlation from a multivariate mixed model, when station and on-farm data share a design that supports it.

## Interpretation

On the synthetic data (15 genotypes, 3 locations by 3 replicates on station, 600 tricot participants), station H2 is 0.88 (simulated value 0.83). The on-farm ranking is highly reliable (split-half 0.97, Spearman-Brown 0.98). Station BLUPs and on-farm log-worth agree moderately (Spearman 0.65, 95% interval 0.18 to 0.89), and 3 of the top 5 genotypes coincide. With 15 genotypes the interval is wide. G13 shows how this matters. It is mid-ranked on station but the most preferred on-farm, which is the kind of genotype on-farm testing exists to find.

A low correlation does not show either source is wrong. Farmers may value traits not measured on station, and on-farm environments differ from stations.

## Limitations

- With few genotypes the correlation interval is wide. Report it.
- Entry-mean H2 assumes a balanced design. Use Cullis H2 otherwise.
- The split-half reliability depends on the number of participants per genotype. It is not H2. Use the two-step approach above for on-farm H2.

## References

- Dorado-Betancourt H, van Eeuwijk F, van Etten J, Ramirez-Villegas J, de Sousa K, Daudi H, Ndegwa M, Mendes T, van Heerwaarden J (2026). Estimating on-farm genotypic performance and variability using ranking data. *Theoretical and Applied Genetics* 139, 231. https://doi.org/10.1007/s00122-026-05319-1

## Files

- `script/helper/functions.R` holds the documented functions.
- `script/01-analysis.R` is the workflow. Open the `.Rproj` file and run it, or run `Rscript script/01-analysis.R` from this folder.
- `script/helper/simulate-data.R` simulates station and on-farm data for the same genotypes.
- `tests/` holds the tests, run with `Rscript tests/run-tests.R`.

## In Python

The R script is the source of truth. `script/python/` translates it function by function with [pyPlackettLuce](https://github.com/AgrDataSci/pyPlackettLuce) and [pygosset](https://github.com/AgrDataSci/pygosset), for people and AI agents that cannot run R.

```sh
pip install -r ../../requirements-python.txt
pip install --no-deps -r ../../requirements-pygosset.txt
python3 script/python/01-analysis.py
python3 -m pytest tests/test_python_parity.py
```

- `script/python/functions.py` and `script/python/01-analysis.py` mirror the R functions and workflow.
- The Python workflow reads `data/synthetic-station.csv` and `data/synthetic-farm.csv`, which `tests/make-reference.R` writes, because NumPy cannot reproduce R's random numbers.
- `tests/make-reference.R` writes the R outputs to `tests/reference/`. `tests/test_python_parity.py` checks that Python gives the same on-farm worth, split-half reliability and agreement as R to 1e-6, and the same station variance components, heritability, BLUPs and conditional standard deviations as lme4 to 1e-4.
- Split halves and bootstraps take NumPy draws by default, so they differ from R within sampling error. The functions accept `splits` and `draws`, and the parity test passes them the ones R drew.
- lme4 has no Python port. `script/python/lmm.py` fits the same model by REML (profiled criterion over the same bounded parameters as lme4) and returns the variance components, BLUPs and conditional standard deviations. It agrees with lme4 to the optimiser tolerance, about 1e-4. It covers random intercepts only, which is all this use case needs.
- A change goes into R first. Then run `Rscript tests/make-reference.R`, commit the reference files, and update the Python until the parity test passes. The R test fails while the committed reference is out of date.
