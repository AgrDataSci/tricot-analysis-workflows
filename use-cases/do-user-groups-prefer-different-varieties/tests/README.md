# Tests

Run from the use-case folder with `Rscript tests/run-tests.R`.

- The adjusted Rand index is 1 for identical partitions and near 0 for random ones.
- The two simulated segments are recovered (k = 2, adjusted Rand index above 0.6) and preference heterogeneity is detected.
- A binary factor in the Gower distance hijacks the partition, and the influence diagnostic flags it.
- Variable selection (VarSelLCM) recovers the segments with household head included and declares it irrelevant.
- Pairwise tests separate clusters with different preferences and not clusters with the same preferences.
- FAMD scores recover the segments when only the leading component is kept.
- No heterogeneity is detected when segments share preferences.
- Unstable cluster solutions are reported rather than forced.
- Cluster profiles cover numeric and categorical covariates.
- The committed reference in `reference/` and `../data/synthetic-tricot.csv` and `../data/synthetic-known-groups.csv` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. Python gives the same eligibility, confounding, stratified and pooled tests, worth with quasi-standard errors, agreement, balanced ranking, Gower and PAM search, FAMD scores (up to sign), variable influence, preference tests, worth per cluster and profiles as R, to 1e-6.
