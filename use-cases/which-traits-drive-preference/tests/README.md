# Tests

Run from the use-case folder with `Rscript tests/run-tests.R`. They also run on GitHub Actions at every push.

- Row-level tau averages to the `gosset::kendallTau()` estimate.
- Partial correlations match the closed form for three variables.
- The known drivers (yield, taste) are recovered and the confounded trait (colour) is dropped.
- Disconnected rankings are flagged.
- Invalid best/worst encoding (best equal to worst, letters outside A, B, C, missing) is dropped and counted.
- Traits never ranked by the same participants stop the analysis with a clear error.
- The committed reference in `reference/` and `../data/synthetic-tricot.csv` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. Python gives the same valid rows, Kendall tau and partial correlation matrices, bootstrap intervals and backward selection as R, to 1e-6.
