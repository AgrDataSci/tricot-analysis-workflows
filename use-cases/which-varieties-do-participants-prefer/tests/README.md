# Tests

Run from the use-case folder with `Rscript tests/run-tests.R`.

- Estimated log-worth recovers the simulated truth (correlation above 0.9).
- The true best variety beats the check and leads the top-3 probability.
- Intervals cover the true log-worth for most varieties.
- The model rejects equal preference.
- Disconnected rankings are flagged.
- Invalid best/worst entries are dropped and counted.
- The committed reference in `reference/` and `../data/synthetic-tricot.csv` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. The worth table, intervals, probability of beating the check, model adequacy and data loss agree with R to 1e-6. The top-3 bootstrap is checked by the same properties as in R.
