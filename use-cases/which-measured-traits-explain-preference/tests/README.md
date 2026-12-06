# Tests

Run from the use-case folder with `Rscript tests/run-tests.R`.

- Estimates are matched to genotypes by name, also when a genotype is missing for one trait.
- BLUEs recover the simulated genotype values.
- Low repeatability is reported, and BLUPs shrink that trait the most.
- Region confounded with genotype is reported.
- Derived texture traits (gumminess, chewiness) are flagged as collinear, and the component traits pass.
- pladmm recovers the direction of the trait effects, and the trait model is adequate.
- Shuffled covariate rows give the same model.
- Too many covariates for the number of genotypes stop the fit.
- Sensitivity to measurement error is summarized.
- The committed reference in `reference/` and `../data/synthetic-lab.csv` and `../data/synthetic-consumers.csv` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. Python gives the same BLUEs, collinearity checks, trait effects, adequacy test and sensitivity to measurement error as R to 1e-5, and the same BLUPs, conditional standard errors and repeatability as lme4 to 1e-4.
