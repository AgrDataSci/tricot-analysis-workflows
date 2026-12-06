# Tests

- `test-does-this-variety-fit-the-product-profile.R`, on synthetic data: ties dropped, latest valid moment kept, profile weights by tier and shared tiers, simulated drivers of choice recovered, gate passes the all-round entry and fails the small-grained one whose yield is best, nice-to-have traits never gate.
- `test-open-data.R`, on the groundnut data: `script/02-groundnut-tanzania.R` runs end to end and its reliabilities and Kendall tau match the Python reference in `reference-python/` within 0.005.
- The committed reference in `reference/` and the synthetic trial in `../data/` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. Python gives the same Kendall tau, reliabilities, profile weights, gate verdicts and indices as R, to 1e-6, on the synthetic trial and on the groundnut data of Tanzania, and the same tree on the groundnut data.
