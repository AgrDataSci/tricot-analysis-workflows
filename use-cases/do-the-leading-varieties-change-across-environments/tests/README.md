# Tests

Run from the use-case folder with `Rscript tests/run-tests.R`.

- Rankings are built one row per participant and trait.
- The top set is the first k varieties of the pooled model, best first, and the leaders rule starts with the pooled leader.
- The degrees of freedom are (k - 1) x (environments - 1) for the top set and (varieties - 1) x (environments - 1) over all varieties.
- The top-set test detects a swap between the two leaders.
- The top-set test does not react to G x E among the other varieties, while the test over all varieties does. This is the check that the first test design failed.
- With no G x E neither test is significant.
- Permutations within strata keep every participant in its stratum, and permutation P-values use the draws given and stay in (0, 1].
- The order of the leaders by environment shows the swap, with pairwise probabilities on the right side of 0.5.
- A tree tested on the leaders splits on the covariate that sets the environment, and does not split when only other varieties change.
- The power simulation keeps the design of the data and summarises power by test.
- The committed reference in `reference/` and `../data/example-*.csv` match the R workflow. Regenerate them with `Rscript tests/make-reference.R` after any change to the R functions.

`test_python_parity.py` checks the Python translation in `script/python/` against that reference, run with `python3 -m pytest tests/test_python_parity.py`. Python gives the same candidates, top sets and leaders, deviances, degrees of freedom, chi-squared and permutation P-values, order of the leaders with pairwise probabilities, tree over all varieties and power as R, to 1e-6. The tree tested on the top set is R only and the test checks that Python refuses it.
