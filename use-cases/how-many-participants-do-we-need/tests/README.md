# Tests

Run from the use-case folder with `Rscript tests/run-tests.R`.

- Simulated rankings give each participant three ranked items.
- Simulated rankings recover the log-worths they were drawn from.
- More participants give a higher Kendall tau and a higher chance of finding the best item.
- The same seed gives the same curve.
- The target number of participants is read from the curve, and is NA when out of reach.
- Subsampling the real answers overstates accuracy compared with simulating new participants.
- The committed reference in `reference/` and `../data/synthetic-tricot.csv` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. Python gives the same log-worths, design curve, target sizes and naive subsample agreement as R, to 1e-6.
