# Does this variety fit the product profile?

**Status** tested-on-synthetic-data, draft. The R scripts and tests run in the continuous integration of the repository. The numbers on open data below come from the Python reference in `script/other-language/`. `tests/test-open-data.R` runs `script/02-groundnut-tanzania.R` in CI, and the R reliabilities and Kendall tau agree with the Python reference within 0.005 (CI run of 2026-12-01). Standard errors differ: R uses quasi standard errors (Naliendele 2016 pooled 0.036), Python the delta method (0.048), so the Python intervals below are the wider of the two. The Python translation in `script/python/` matches R on the synthetic trial and on the groundnut data.
**Decision record** [target product profiles](../../decisions/product-profile.md), a draft awaiting review
**Derived from** the section "Selection with a target product profile" of the gari-eba vignette in gosset 2.0.1. No archived script.

## Scientific question

Which entries of a tricot trial fit the target product profile of the breeding programme, and do the profile's priorities match what drives farmers' choice?

## Intended use

Use it at the end of a tricot analysis, when the question moves from rankings to a decision for breeding, seed systems or scaling. It links the trial to a GloMIP profile through four steps: beat the check, what drives choice, does the ranking hold across environments, and the profile gate and index.

## Input data

| File | Content |
|---|---|
| rankings | one row per site, genotype and trait, with `site_id`, `season`, `trait`, `moment_days`, `genotype` and `rank` (1 is best) |
| profile | one row per profile trait, with `tpp_id`, `tpp_trait` and `requirement` as in GloMIP |
| trait map | one row per farmer trait and profile trait, `tricot_trait` and `tpp_trait` |
| environment | optional, one row per site with the covariates for the tree, such as zone or climate |

Name the check. Use the most recent overall-type question as overall preference, as the [ranking decision record](../../decisions/ranking.md) asks.

## Approach

1. **Beat the check.** Plackett-Luce on overall preference, `gosset::reliability()` against the check, per season and pooled.
2. **What drives choice.** Kendall tau between each trait ranking and the overall ranking of the same farmer, `gosset::kendallTau()`.
3. **Does it hold.** A Plackett-Luce tree on season and agroecological zone (`PlackettLuce::pltree`), plus the same model fitted in prespecified groups.
4. **Gate and index.** Reliability per trait, a gate on essential traits and two indices, one weighted by the profile and one by the farmers. See the decision record.

## Worked example on open data

Groundnut in Tanzania, the five TARI trials in tricot-data (2021 `b22faa486952`, 2021-22 `6cb1e0412309`, 2022-23 `7525d0c24f31`, 2023-24 `f9d88801f7fa`, 2024-25 `c3c46a31b5cb`, CC0, tricot-data commit 06ffdbd). Overall preference from 1,186 farmers (137, 153, 350, 306 and 240). Check Mnanje 2009, the commercial check grown in every season. Agroecological zones as TARI groups regions (`data/tz-regions-zones.csv`). Profiles TPP00413 (early, tan, low altitude), TPP00414 (medium, red, mid altitude) and TPP00420 (medium, tan, mid altitude) of the ESA groundnut breeding team, led by Happy Daudi, retrieved from GloMIP on 2026-12-01. Run with `script/other-language/groundnut_tanzania.py` on 2026-12-01. Outputs in `output/groundnut-tanzania/`. Figures are written at 300 dpi. `script/other-language/map_groundnut_tanzania.py` draws the farmers who ranked overall preference by season over the zones, in the Equal Earth projection, from the tricot-data coordinates and Natural Earth admin-1 regions (`map-zones.png`). 1,178 of the 1,186 farmers have published coordinates.

**Regions and zones.** Only 2024-25 records the region. Earlier sites take the region of the nearest site with a recorded region in the Tanzanian trials of tricot-data (`script/other-language/assign_regions.py`). Half of them lie within 1.1 km of that site and 84% within 10 km; 45 farmers with an overall ranking lie more than 25 km away. Central (Dodoma, Tabora, 318 farmers), Southern highlands (Songwe, Katavi, Iringa, 340), Southern (Mtwara, Ruvuma, Lindi, 283) and Western (Kigoma, Shinyanga, Simiyu, 146) each hold farmers from all five seasons. Lake (74) and Eastern (17) are too small to analyse alone.

**Beat the check.** Of the 29 entries that at least 50 farmers ranked, two clearly beat Mnanje 2009 over five seasons: TARIKA 2, released in July 2025 (0.62, SE 0.06, 58 farmers in 2021 and 2024-25), and Naliendele 2016, released to replace Mnanje 2009 (0.58, SE 0.05, 128 farmers in three seasons). Tanzanut 2016, released to replace Mangaka 2009, is level with Mnanje 2009 (0.52) and with Mangaka 2009 (0.52 against it). Fourteen entries are clearly below the check.

**What drives choice.** Grain colour (tau 0.69), marketability (0.66) and grain size (0.62) lead, then yield (0.46). Disease resistance (0.13) and vigour (0.12) barely relate to overall preference. This agrees with Daudi et al. (2026), who found seed colour and kernel size drove preference.

**Does it hold across zones.** No. In the Southern zone nothing beats Mnanje 2009: Naliendele 2016 is at 0.30 (SE 0.09), Tanzanut 2016 at 0.32 and TARIKA 2 at 0.47. In the Central zone every release beats it: TARIKA 2 0.88 (SE 0.06), TARIKA 1 0.72, Tanzanut 2016 0.68, Naliendele 2016 0.66. In the Southern highlands Naliendele 2016 holds (0.66, SE 0.09) while TARIKA 1 and 2 fall below 0.45. The Western zone is too uncertain to call (SE 0.13 to 0.14). The Plackett-Luce tree on season and zone in R (alpha 0.05 with Bonferroni, minimum node 10%) finds no split and keeps all 1,178 farmers in one node. The tree tests all 56 worths at once, so a shift in a few entries can pass unseen. Read the zone pattern as a lead to test, not a result. A targeted contrast for Naliendele 2016, Southern against Central or the Southern highlands, gives z of about 2.8 with the Python standard errors. Each release was ranked by 10 to 42 farmers per zone.

**Gate and index.** For the traits farmers ranked, the three profiles ask the same: yield and disease resistance are Essential: Improve, drought tolerance, maturity, kernel size, colour and shelling Essential: Maintain, haulm yield, oil content and vigour Nice to Have. They differ on seed colour, duration and altitude, which the rankings do not record. No entry passes the full gate against Mnanje 2009. 44 fail, 36 of them on kernel size, and 11 have too few farmers for a verdict. Naliendele 2016 fails on maturity alone (0.43), which may mean it matures later than farmers like, and leads the released varieties on the farmer-weighted index (0.53). Profile weights put disease resistance first (0.16), farmers put it near last (0.03), and farmers put colour and grain size first (0.18 and 0.16) where the profile gives them 0.11.

## What the results cannot support

- A ranking says whether farmers prefer an entry to the check, not whether it meets the 100 or 120 day maturity or the 100-seed weight of a profile. Those need station data.
- Zones before 2024-25 are assigned from the nearest recorded site, not recorded. Sites near a zone boundary may sit in the wrong zone.
- A zone difference is between places, not a test of why they differ. The check itself does best in the Southern zone, so reliabilities there are low for every entry.
- Altitude, which defines the segments, is not in the data.
- Seed colour of the entries is not in tricot-data, so entries cannot be assigned to the red or tan segment here.
- Rankings do not establish adoption or market share.

## Credit

Following the workflow from Bioversity International. Data from TARI (Happy Daudi and Joachim Madeni) through tricot-data. Profiles from GloMIP.

## In Python

The R script is the source of truth. `script/python/` translates it function by function with [pyPlackettLuce](https://github.com/AgrDataSci/pyPlackettLuce) and [pygosset](https://github.com/AgrDataSci/pygosset), for people and AI agents that cannot run R.

```sh
pip install -r ../../requirements-python.txt
pip install --no-deps -r ../../requirements-pygosset.txt
python3 script/python/01-analysis.py
python3 -m pytest tests/test_python_parity.py
```

- `script/python/functions.py` and `script/python/01-analysis.py` mirror the R functions and workflow.
- The Python workflow reads `data/synthetic-rankings.csv`, `data/synthetic-tpp.csv` and `data/synthetic-trait-map.csv`, which `tests/make-reference.R` writes, because NumPy cannot reproduce R's random numbers.
- `tests/make-reference.R` writes the R outputs to `tests/reference/`. `tests/test_python_parity.py` checks that Python gives the same Kendall tau, reliabilities, profile weights, gate verdicts and indices as R, to 1e-6, on the synthetic trial and on the groundnut data of Tanzania, and the same tree on the groundnut data.
- `script/python/02-groundnut-tanzania.py` translates `script/02-groundnut-tanzania.R` and writes to `output/groundnut-tanzania-python/`. When the tree splits, regret uses bootstrap draws, so its standard errors differ from R within sampling error.
- `script/other-language/` and `tests/reference-python/` hold the older Python reference run, written before the ports, that produced the numbers in this README. It is not a checked translation.
- A change goes into R first. Then run `Rscript tests/make-reference.R`, commit the reference files, and update the Python until the parity test passes. The R test fails while the committed reference is out of date.
