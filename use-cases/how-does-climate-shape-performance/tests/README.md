# Tests

Run from the use-case folder with `Rscript tests/run-tests.R`.

- The phenology window matches the simulated flowering date, and cooler plots have longer windows.
- Phenology must be provided, not guessed.
- Plots that do not reach the stage get no window, with a warning.
- Window indices reproduce the simulated heat.
- The tree splits on heat and not on rainfall.
- Window sensitivity returns one row per window.
- Unsupported spatial extrapolation is flagged.
- The committed reference in `reference/` and `../data/synthetic-trial.csv` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. Python gives the same phenology windows, climate indices, tree splits, worth per node, window sensitivity and extrapolation flags as R, to 1e-6 (worth per node to 1e-5).
