# Does this variety fit the product profile?

**Status** draft. The R scripts and tests run in the continuous integration of the repository. The numbers on open data below come from the Python reference in `script/other-language/`, and `tests/test-open-data.R` checks that the R script reproduces its point estimates.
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
| environment | optional, one row per site with the covariates for the tree |

Name the check. Use the most recent overall-type question as overall preference, as the [ranking decision record](../../decisions/ranking.md) asks.

## Approach

1. **Beat the check.** Plackett-Luce on overall preference, `gosset::reliability()` against the check, per season and pooled.
2. **What drives choice.** Kendall tau between each trait ranking and the overall ranking of the same farmer, `gosset::kendallTau()`.
3. **Does it hold.** A Plackett-Luce tree on season and climate (`PlackettLuce::pltree`), plus the same model fitted in prespecified groups.
4. **Gate and index.** Reliability per trait, a gate on essential traits and two indices, one weighted by the profile and one by the farmers. See the decision record.

## Worked example on open data

Groundnut in Tanzania, the two latest TARI trials in tricot-data (2023-24, `f9d88801f7fa`, and 2024-25, `c3c46a31b5cb`, CC0, tricot-data commit 06ffdbd). Overall preference from 306 and 240 farmers. Check Mnanje 2009, the commercial check grown in every TARI trial since 2021. Profiles TPP00413 (early, tan, low altitude), TPP00414 (medium, red, mid altitude) and TPP00420 (medium, tan, mid altitude) of the ESA groundnut breeding team, led by Happy Daudi, retrieved from GloMIP on 2026-12-01. Rainfall (CHIRPS v3) and mean maximum temperature (CHIRTS-ERA5) from planting to day 120 for 534 farms, from the maniva environmental data server. Run with `script/other-language/groundnut_tanzania.py` on 2026-12-01. Outputs in `output/groundnut-tanzania/`.

**Beat the check.** Naliendele 2016, released to replace Mnanje 2009, is preferred over it with probability 0.61 (SE 0.06) pooled, 0.59 in 2023-24 and 0.64 in 2024-25. TARIKA 2, tested in 2024-25 only, reaches 0.61 (SE 0.09) there. Tanzanut 2016, released to replace Mangaka 2009, is level with Mnanje 2009 (0.50) and with Mangaka 2009 (0.51). Most ICGV-SM and ICGIL lines sit between 0.34 and 0.45, and ICGV-SM 16618 is level with the check (0.50).

**What drives choice.** Grain colour (tau 0.62), marketability (0.60) and grain size (0.54) lead, then yield (0.43). Disease resistance (0.09) and vigour (0.11) barely relate to overall preference. This agrees with Daudi et al. (2026), who found seed colour and kernel size drove preference.

**Does it hold.** Naliendele 2016 ranks first in both seasons, so its worst regret across seasons is zero. Its advantage is larger at cooler farms (0.67 against 0.52 at warmer farms, split at the median of 29.9 C) and at drier farms (0.63 against 0.56). Rankings of the shared entries agree moderately between groups (Kendall tau of worths 0.49 between seasons, 0.39 between rainfall halves, 0.24 between temperature halves). Whether any of these differences passes the tree test is in `output/groundnut-tanzania-R/tree.txt` from the R script.

**Gate and index.** For the traits farmers ranked, the three profiles ask the same: yield and disease resistance are Essential: Improve, drought tolerance, maturity, kernel size, colour and shelling Essential: Maintain, haulm yield, oil content and vigour Nice to Have. They differ on seed colour, duration and altitude, which the rankings do not record. No new entry passes the full gate against Mnanje 2009. Most fail on kernel size. Naliendele 2016 fails on drought tolerance (0.33, SE 0.08, 2024-25 only) and maturity (0.43), and leads the farmer-weighted index (0.54). Profile weights put disease resistance first (0.16), farmers put it last (0.03), and farmers put colour and grain size first (0.18 and 0.15) where the profile gives them 0.11.

## What the results cannot support

- A ranking says whether farmers prefer an entry to the check, not whether it meets the 100 or 120 day maturity or the 100-seed weight of a profile. Those need station data.
- Drought tolerance was ranked in one season by 136 farmers who also ranked overall preference. A gate on it is provisional.
- Temperature from planting to day 120 stands in for altitude, which defines the segments. It is an inference, not a measurement of altitude.
- Seed colour of the entries is not in tricot-data, so entries cannot be assigned to the red or tan segment here.
- Rankings do not establish adoption or market share.

## Credit

Following the workflow from Bioversity International. Data from TARI (Happy Daudi and Joachim Madeni) through tricot-data. Profiles from GloMIP.
