# Target product profiles

Status: draft rationale prepared with Kauê de Sousa (Bioversity International), 2026-12-01, first worked on the cassava gari-eba vignette in gosset 2.0.1 and then on groundnut in Tanzania. Not yet reviewed. This is not independent validation of cited studies or software.

## Question

Which entries of a tricot trial fit the target product profile (TPP) of the breeding programme, and how do the profile's priorities compare with what drives farmers' choice?

## Default approach

- **Profiles come from GloMIP.** Read the profile of the market segment the trial serves from [GloMIP](https://glomip.cgiar.org/target-product-profiles), with its ID, market segment, traits, requirement levels (Essential: Improve, Essential: Maintain, Nice to Have), desired scores and economic weights. Record the retrieval date, since profiles are edited.
- **Map farmer traits to profile traits.** Write the map as a table, one row per farmer-ranked trait and profile trait. One farmer question can cover several profile traits (disease resistance covers rosette, early and late leaf spot). Several farmer questions can cover one profile trait (grain yield and pod yield both cover yield). Profile traits no farmer question covers are named in the report as unassessed. Farmer traits no profile trait covers, such as marketability, are kept out of the gate and index and reported beside them.
- **Probability of beating the check, trait by trait.** Fit a Plackett-Luce model per trait with pseudo-rankings and report `gosset::reliability()` against the check of the trial, with its quasi standard error.
- **Gate.** An entry fails when its reliability plus one standard error is below 0.5 for any essential trait, that is when farmers clearly rank it below the check on a trait the profile requires. Nice-to-have traits never gate. One standard error is lenient on purpose, so that the gate removes clear losers and leaves close calls to the index and to station data. The multiplier is an argument. An entry that fewer than 50 farmers ranked for an essential trait, or that was never ranked for one, gets "insufficient data" rather than a pass: with 20 farmers the interval is too wide to fail anyone.
- **Index.** Average the trait reliabilities of each entry with two sets of weights. Profile weights are tiers 3, 2 and 1 for the three requirement levels, shared among farmer traits that map to the same profile trait, because GloMIP economic weights are zero in most profiles. When the profile has economic weights, use them. Farmer weights are the positive Kendall tau of each trait with overall preference. An index of 0.5 equals the check.
- **Report the two indices side by side.** Where they agree, the decision is robust. Where they disagree, the gap is evidence for the profile owners, not a reason to replace their weights with the farmers'.
- **Stability before recommendation.** Check whether the ranking holds across seasons and environments with a Plackett-Luce tree, following [climate and environmental data](climate-environment.md), before recommending one entry for the whole target population of environments.

## Alternatives

- A gate at 1.96 standard errors, or on the probability that reliability is below 0.5.
- Desired scores as thresholds on measured station traits, with the rankings only for the traits the station cannot measure, such as marketability.
- Weights elicited from the breeding team, or economic weights where they exist.
- Separate profiles and indices per market segment when the segments differ in the traits farmers ranked.

## What the results cannot support

- A ranking says better or worse than the check, not whether a threshold in the profile is met. "Lower than 100 days to maturity" or "100-seed weight above 50 g" need measurements.
- The index is relative to the check. A weak check makes every entry look good, and a strong check the reverse. Name the check and its role.
- Farmer weights describe association with overall preference in the trial, not causal importance, and they depend on which traits were asked.
- Segment assignment needs seed colour, duration and the environment of each entry, which a ranking does not carry.
- Rankings do not establish adoption or market share.

## Sources

- GloMIP, Global Market Intelligence Platform, target product profiles, CGIAR.
- Daudi et al. (2026) found seed colour and kernel size drove overall preference of groundnut in Tanzania, see the [breakthrough products](breakthrough-product.md) record.
- [de Sousa et al. 2023, SoftwareX, gosset](https://github.com/AgrDataSci/tricot-knowledge-base/blob/main/papers/desousa-2023-softwarex.md)
- Eskridge and Mumm (1992) for reliability against a check.
