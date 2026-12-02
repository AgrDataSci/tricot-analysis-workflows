# Tests

- `test-does-this-variety-fit-the-product-profile.R`, on synthetic data: ties dropped, latest valid moment kept, profile weights by tier and shared tiers, simulated drivers of choice recovered, gate passes the all-round entry and fails the small-grained one whose yield is best, nice-to-have traits never gate.
- `test-open-data.R`, on the groundnut data: `script/02-groundnut-tanzania.R` runs end to end and its reliabilities and Kendall tau match the Python reference in `reference-python/` within 0.005.
