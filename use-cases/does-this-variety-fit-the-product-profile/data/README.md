# Data

| File | Content | Source and licence |
|---|---|---|
| `groundnut-tza-rankings.csv` | farmer rankings, one row per site, genotype and trait (`season`, `site_id`, `trait`, `moment_days`, `genotype`, `rank`, 1 is best) of the TARI groundnut trials 2023-24 (`f9d88801f7fa`) and 2024-25 (`c3c46a31b5cb`) | tricot-data, CC0, commit 06ffdbd, written by `script/other-language/extract_open_data.py` |
| `weather-groundnut-tza.txt` | per site, total rainfall (mm, CHIRPS v3) and mean maximum temperature (C, CHIRTS-ERA5) from planting to day 120, for sites with an overall ranking and a planting date | maniva environmental data server, `tricot_weather`, retrieved 2026-12-01. Gridded estimates for the cell of the published coordinates, not station readings |
| `tpp-groundnut-eaf.csv` | traits, requirement levels and desired scores of GloMIP profiles TPP00413, TPP00414 and TPP00420 (ESA groundnut breeding team, lead Happy Daudi) | glomip.cgiar.org, retrieved 2026-12-01 |
| `tpp-trait-map.csv` | which farmer-ranked trait covers which profile trait | written for this use case |

The synthetic data for the tests and `script/01-analysis.R` come from `script/helper/simulate-data.R`.
