# Data

## Synthetic example

`script/helper/simulate-data.R` simulates 900 participants in three trials, each trial spanning three environments (E1, E2, E3), so trial and environment are not the same thing. Each participant ranks three of eleven items (ten varieties and a check) for germination, yield and overall preference. The traits share one worth with a small trait-specific deviation. Variety 01 and Variety 02 lead. In the default scenario `leaders` they swap places in E3 and every other variety keeps its worth. In `others` the five weakest varieties reverse their order in E3 and the leaders keep theirs. In `none` nothing changes. Each participant has a rainfall value that depends on the environment and a farm size that does not.

- `example-rankings.csv`, one row per participant, trait and item, with columns `id`, `trial`, `environment`, `trait`, `item` and `rank` (1 best).
- `example-participants.csv`, one row per participant, with `id`, `trial`, `environment`, `rainfall` (mm) and `farm_size` (ha).

Both are written by `tests/make-reference.R` from `simulate_tricot()`, because the Python translation cannot reproduce R's random numbers. The R tests check that they still match the simulation.

## Okra in Benin and Mali

Four farmer-managed tricot trials of okra by the World Vegetable Center, published in [tricot-data](https://github.com/AgrDataSci/tricot-data) under CC0 1.0 (https://doi.org/10.5281/zenodo.17112491): `okra-BEN-3aec31c2d6e6`, `okra-BEN-7314993d7741`, `okra-MLI-9d74b18afc10` and `okra-MLI-2ab3d2834ddc`, run between 2022 and 2024. Written by `script/helper/prepare-okra-data.R`, which reads the trial files and keeps the rankings of germination, plant survival and vigour at the vegetative stage, and the planting date of each site. Sites without a planting date are dropped. Coordinates and personal variables are left out.

- `okra-rankings.csv`, columns `id` (site), `trial`, `environment`, `trait`, `item` (genotype) and `rank` (1 best).
- `okra-participants.csv`, columns `id`, `trial`, `country`, `planting_date`, `season` and `environment`.

The environment is country by season of planting. Benin is taken as rainy from April to October and Mali from June to October, and other months as dry season. This is a coarse choice for an example, explained in the preparation script. Season, country and trial are partly confounded.

Credit the World Vegetable Center as data producer and cite tricot-data when you use these files.

## Your own data

Place a long table with the columns of `example-rankings.csv` and a participant table with `id`, `trial`, `environment` and any covariates in this folder, document them here (variables, units, source and licence), and replace the reading step in `script/01-analysis.R`.
