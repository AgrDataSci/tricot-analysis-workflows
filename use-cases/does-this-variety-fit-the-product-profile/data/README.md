# Data

| File | Content | Source and licence |
|---|---|---|
| `groundnut-tza-rankings.csv` | farmer rankings, one row per site, genotype and trait (`season`, `site_id`, `trait`, `moment_days`, `genotype`, `rank`, 1 is best) of the five TARI groundnut trials, 2021 to 2024-25 | tricot-data, CC0, commit 06ffdbd, written by `script/other-language/extract_open_data.py` |
| `site-regions.csv` | region and agroecological zone of each site, `source` recorded (2024-25) or nearest site, with `distance_km` to it | written by `script/other-language/assign_regions.py` from tricot-data |
| `tz-regions-zones.csv` | regions of Tanzania grouped into the agroecological zones TARI uses | supplied by Kauê de Sousa, 2026-12-01 |
| `tpp-groundnut-eaf.csv` | traits, requirement levels and desired scores of GloMIP profiles TPP00413, TPP00414 and TPP00420 (ESA groundnut breeding team, lead Happy Daudi) | glomip.cgiar.org, retrieved 2026-12-01 |
| `tpp-trait-map.csv` | which farmer-ranked trait covers which profile trait | written for this use case |

The synthetic data for the tests and `script/01-analysis.R` come from `script/helper/simulate-data.R`.

`synthetic-rankings.csv`, `synthetic-tpp.csv` and `synthetic-trait-map.csv` are the synthetic trial, written by `tests/make-reference.R`. The Python translation reads them, since NumPy cannot reproduce R's random numbers. The R tests check that they still match the simulation.
