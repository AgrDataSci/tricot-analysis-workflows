# Tests

Run from the use-case folder with `Rscript tests/run-tests.R`.

- Trials without coordinates, dates or overlapping genotypes are excluded.
- The metric with the most data is chosen per trial, with the priority list as tie-breaker.
- Ranking direction follows the metric, and tied values share a rank.
- Absent genotypes are zero in the rank matrix.
- Ties are resolved by keeping one genotype at random, and ranks stay consecutive.
- Disconnected and rare genotypes are removed until the network is strongly connected.
- A later crop cycle starts where the previous one ended.
- The climate indices reproduce the simulated maximum dry spell.
- Near-zero variance covariates are removed and strong correlations reported.
- Block-level trials give one ranking per block and cycle.
- The tree separates the dry evaluation periods on a rainfall index and never on temperature.
- The dry-sensitive genotypes lose worth under dry conditions.
- Split stability reports frequencies per variable and cut points.
- Reliability, evaluations per node and goodness of fit are reported.
- The committed reference in `reference/` and the synthetic data in `../data/` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. Python gives the same trial screening, metric choice, rank matrix, tie resolution, network filter, evaluation windows, climate indices, covariate screening, tree, split stability and node evaluations as R to 1e-6, and the same worth, reliability and fit statistics to 1e-5.
