# Tests

Run from the use-case folder with `Rscript tests/run-tests.R`.

- Station heritability is within 0.1 of the simulated value, averaged over five simulated trials.
- BLUPs track the simulated genetic values.
- Agreement is detected when farmer preference follows genetic value.
- No agreement is claimed when preference is unrelated to genetic value.
- On-farm reliability is high with many participants and lower with few.
- Mismatched genotype names are reported.
- The committed reference in `reference/` and `../data/synthetic-station.csv` and `../data/synthetic-farm.csv` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. Python gives the same on-farm worth, split-half reliability and agreement as R to 1e-6, and the same station variance components, heritability, BLUPs and conditional standard deviations as lme4 to 1e-4.
