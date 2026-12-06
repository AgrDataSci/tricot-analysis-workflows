# Tests

Run from the use-case folder with `Rscript tests/run-tests.R`.

- Attribute effects recover the simulated values.
- The attribute table is matched by name, so shuffling its rows does not change the result, and missing concepts stop the analysis.
- The additive model is not rejected when the truth is additive.
- A missing interaction is detected by the adequacy test.
- Group differences in price sensitivity are detected.
- Predictions outside the tested levels are refused.
- The committed reference in `reference/` and `../data/synthetic-concept-test.csv` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. Python gives the same attribute effects, standard errors, adequacy test, effects by group and predictions as R, to 1e-5 (the attribute model stops at its own convergence tolerance in both languages).
