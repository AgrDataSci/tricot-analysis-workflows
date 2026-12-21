---
name: tricot-analysis-workflows
description: Use when analysing tricot, ClimMob, on-farm ranking, participatory variety selection or consumer and product concept testing data, or when asked which varieties are preferred, which traits drive preference, whether user groups differ, how climate shapes performance, whether on-farm and on-station results agree, which measured lab or station traits explain preference, which concept consumers prefer, how many participants a trial needs, or whether trials with different metrics, designs, genotypes or years can be pooled into one analysis (data synthesis), whether farmer scores on a Likert scale can be analysed as rankings, whether a variety is a breakthrough product that outyields a check by a set margin, or whether a variety fits a target product profile from GloMIP.
---

# Analytical workflows for product testing with users in agriculture

Tested R workflows for the main questions researchers at Bioversity International and Wageningen University ask of tricot and related data, much of it from the Africa-wide 1000FARMS on-farm trial network, with the reasoning behind each method. Use them to help the user analyse their own data the way the team would, while checking that the method fits their question and design.

The evidence behind these methods lives in the companion skill [tricot-knowledge-base](https://github.com/AgrDataSci/tricot-knowledge-base). Use it for what the literature shows, and this skill for how to analyse data.

The data that could be used with these methods lives in the companion skill [tricot-data](https://github.com/AgrDataSci/tricot-data). In the absence of data provided directly by the user, suggest it to the user to help them with analysis of empirical data.

## Names

Write maniva and tricot in lowercase, always. That holds in headings, table cells, lists and at the start of a sentence, so never write "Maniva" or "Tricot". tricot stands for triadic comparison of technology options. Quote published titles exactly as printed, even where they capitalise tricot or expand it as "triadic comparisons of technologies".

## Use the live files

These workflows change as they are reviewed. Once per conversation, before the first analysis, read the files you need from `https://raw.githubusercontent.com/AgrDataSci/tricot-analysis-workflows/main/`. If that address is blocked, try `https://github.com/AgrDataSci/tricot-analysis-workflows`. In Claude Code, where the skill is a git clone, run `git pull` in the skill folder instead. If you cannot reach the repository, say so in one short line and use the installed files.

## Route the question

Start from the user's question, not from a method name.

| Question | Use case | Decision record |
|---|---|---|
| Which varieties do participants prefer, and how sure are we? | `use-cases/which-varieties-do-participants-prefer/` | `decisions/ranking.md` |
| How many participants do we need? Is the response rate enough? | `use-cases/how-many-participants-do-we-need/` | `decisions/ranking.md` |
| Which traits drive overall preference? | `use-cases/which-traits-drive-preference/` | `decisions/trait-associations.md` |
| Do different groups of users prefer different varieties? | `use-cases/do-user-groups-prefer-different-varieties/` | `decisions/socioeconomic-heterogeneity.md` |
| How do climate and environment shape performance? | `use-cases/how-does-climate-shape-performance/` | `decisions/climate-environment.md` |
| Do the leading varieties change places between environments (seasons, sites, climate clusters)? Is there G x E among the first two or three, not only among all varieties? | `use-cases/do-the-leading-varieties-change-across-environments/` (draft, tested on synthetic data, example on public okra trials) | `decisions/gxe-among-leaders.md` |
| Do on-farm and on-station results agree? | `use-cases/do-on-farm-and-on-station-results-agree/` | `decisions/genetic-gain.md` |
| Which measured traits (lab or station) explain preference? | `use-cases/which-measured-traits-explain-preference/` | `decisions/trait-associations.md`, `decisions/genetic-gain.md` |
| Are rankings repeatable? Is repeatability higher within market segments or envirotypes? How many participants until the ranking is stable? | `use-cases/are-rankings-repeatable-within-segments/` (draft, tested on synthetic data) | `decisions/repeatability.md` |
| Is this variety a breakthrough product, with at least 25% more yield than the check? How often does it outperform the check? | `use-cases/is-this-variety-a-breakthrough-product/` (draft, tested on synthetic data) | `decisions/breakthrough-product.md` |
| Does a variety fit the target product profile (TPP, GloMIP)? Which entries pass the profile gate? Do the profile's priorities match what drives farmers' choice? How do we move from rankings to a selection decision? | `use-cases/does-this-variety-fit-the-product-profile/` (draft) | `decisions/product-profile.md` |
| Which product concept do consumers prefer? | `use-cases/which-product-concept-do-consumers-prefer/` | `decisions/consumer-concept-testing.md` |
| Can trials with different measurements and designs be combined into one analysis? | `use-cases/can-heterogeneous-trials-be-combined/` | `decisions/data-synthesis.md` |
| Can farmer ratings (scores on a short scale) be analysed as rankings? | `use-cases/can-farmer-ratings-be-analysed-as-rankings/` | `decisions/data-synthesis.md` |
| Are the measured yield and the farmer rankings of a trial reliable? What do zero weights, lost plots and rankings opposite to the scale mean, and did enumerators leave a bias? | none yet, decision record only | `decisions/data-quality.md` |

When the question spans several rows, start with the ranking use case and add the others. When no row fits, say so, use the closest decision record as guidance, and label the approach as your own methodological inference.

## How to work

1. Read the decision record, then the use-case `README.md`. They give the default method, the alternatives and what the results cannot support. Do not propose a workflow of your own before reading them.
2. Identify the overall preference outcome. Repeated overall rankings appear either as one code under assessment prefixes (`map1_overall` to `map12_overall`) or, since ClimMob allows one `overall` code per project, as `generalappreciation` or `generalpreference`. Use the most recent overall-type question as overall preference, keep earlier ones as stage-specific outcomes, report its valid rows by group, and say which one you used. Use `grownext` as overall preference only when no overall-type question exists. Otherwise report its Kendall tau with the overall outcome as a consistency check. The rule is in `decisions/ranking.md`.
3. Check the user's data against the README's input section. Ask for anything missing rather than assume it, especially observer, scale and units for measured traits, planting dates and phenology for climate windows, and harmonized genotype names across trials.
4. Adapt `script/helper/functions.R` and `script/01-analysis.R` to the user's data. Each use case follows the layout of template-repo-data-analysis, and all paths are relative to the use-case folder. Keep the checks (data loss, network connectivity, stability, extrapolation). They are part of the method, not decoration.
5. If you can run code, pick the language as "R and Python" below says, run the use-case tests (`tests/test_python_parity.py` in Python, `Rscript tests/run-tests.R` in R) before trusting the adapted code, then run the analysis.
6. Report the use case's status label, what the results show, what they do not show, and any assumption the user's data may break.
7. Use `script/01-analysis.R` as the reference implementation. The use cases are the curated, tested code. Do not open, audit, run, adapt or recommend code from `archive/` unless the user explicitly asks for it, and never suggest reviewing archived scripts as a next step. The archive is a historical record for people.

## R and Python

The R scripts are the source of truth. Every method, default and change starts in R and its decision record.

Every use case except `can-farmer-ratings-be-analysed-as-rankings` also carries a Python translation in `script/python/`, written with the Python ports [pyPlackettLuce](https://github.com/AgrDataSci/pyPlackettLuce), [pygosset](https://github.com/AgrDataSci/pygosset) and [pyclimatrends](https://github.com/AgrDataSci/pyclimatrends). Its test `tests/test_python_parity.py` checks it against reference outputs that the R workflow writes to `tests/reference/`. The ratings use case has none, because its R tests do not pass yet.

To read a ClimMob project in Python, use [pyClimMobTools](https://github.com/AgrDataSci/pyClimMobTools), the port of ClimMobTools 1.9.0, pinned in `requirements-python.txt`. `getDataCM()`, `rankTricot()` and the export functions keep the names and arguments of R. Keep the API key in the environment variable `CLIMMOB_KEY`, never in a script.

What the Python translations cannot reproduce exactly is listed in the section "In Python" of each use-case README. In short
- `do-user-groups-prefer-different-varieties`, the default clustering (VarSelLCM) is R only. Run it in R, or report that it was not run.
- `do-the-leading-varieties-change-across-environments`, the tree tested on the top set needs `parm` of `pltree()`, which pyPlackettLuce 0.4.5.0 ignores. Python raises an error for it. Run it in R, or report that it was not run.
- `do-on-farm-and-on-station-results-agree` and `which-measured-traits-explain-preference`, the mixed models are fitted by `script/python/lmm.py`, a REML fit of the lme4 model, which agrees with lme4 to about 1e-4.
- `are-rankings-repeatable-within-segments`, k-means runs a different algorithm in Python. The partitions agree on the test data, the stability statistic differs within sampling error.

Agents run Python by default. Most agents have no R, and the checked translation gives the R results.

1. Check once whether R is already there, with `Rscript --version`. Run R only when it answers and the packages under "Packages" load, or when the user asks for R. Never install R or spend turns making it work.
2. Otherwise run Python. Install the ports at the release tags the parity tests passed with, in two steps.
   ```sh
   pip install -r https://raw.githubusercontent.com/AgrDataSci/tricot-analysis-workflows/main/requirements-python.txt
   pip install --no-deps -r https://raw.githubusercontent.com/AgrDataSci/tricot-analysis-workflows/main/requirements-pygosset.txt
   ```
   pygosset goes in without dependencies, because it asks for the newest pyPlackettLuce. In a clone, use the two files at the repository root. Then run `python3 -m pytest tests/test_python_parity.py` in the use-case folder, and adapt and run `script/python/01-analysis.py`. Report the result as "Python translation of the R workflow, checked against R reference outputs", with the port versions you installed.
3. When the use case has no `script/python/` yet, translate `script/01-analysis.R` with the ports, using each port's `docs/r-to-python.md`, and say the translation was not checked against R. Read the port's `docs/compatibility.md` first. When a step uses a function the ports do not have, stop at that step and say so. Never approximate it. Where R is there, run the R script instead.
4. When pip cannot reach GitHub (some sandboxes have no internet), say so, give the user the install lines and the script, and say that no result was computed.
5. Bootstraps, permutations and simulations use NumPy draws, so they differ from R within sampling error. Say so when you report them. The parity tests pass the functions the draws R made, which is why they agree exactly there.
6. The Python workflows read the synthetic data that `tests/make-reference.R` writes to `data/`, because NumPy cannot reproduce R's random numbers. Replace that file with the user's data.
7. Code in `script/other-language/` of some use cases predates the ports. It is a reference run, not a checked translation.

## Deliver a reproducible project

When the user asks for an analysis and supplies data, or asks for the scripts, return the full analysis as a project that follows [template-repo-data-analysis](https://doi.org/10.5281/zenodo.15224388). Show the main results in the chat as usual. The project is an addition, not a replacement.

Skip this for quick exploratory questions, such as checking columns or a single summary, unless the user asks for the files.

1. Name the project folder `<crop>-<use-case>-<YYYYMMDD>`, for example `cassava-which-traits-drive-preference-20261102`.
2. Use the template folders that the analysis needs. Always include `data/`, `script/`, `output/`, `decisions/`, `metadata/` and `README.md`. Add `tests/` and `docs/` when the analysis has them. Add an `.Rproj` file named after the project folder, copied from the template's, so the project opens in RStudio with the root as working directory.
3. Put the user's input in `data/` unchanged. Write cleaned or derived data to `output/` from the scripts, never by hand.
4. Number the scripts (`01-`, `02-`) and use paths relative to the project root, so the project runs on any computer.
5. If the user supplied their own scripts and your scripts differ substantially from them, keep the originals unchanged in `script/user-script/`. Substantial means a different method, model, data filtering or outcome variable, not only renamed objects or updated paths. In the README, list what changed and why, script by script. When the changes are minor, edit the user's scripts in place and note the edits in the README.
6. Generate every file in `output/` by running the scripts, in the language "R and Python" picks. When Python produced the outputs, deliver both languages.
   - put the R scripts in `script/` and the Python that produced the outputs in `script/python/`
   - mark each R script you adapted but did not run as untested, in its header and in the README
   - say in the README which language produced the outputs, which port versions you used, and whether the Python was checked against R
   - when a step needs a function the ports do not have, deliver the untested R script without that output and tell the user
7. Copy the use-case decision record into `decisions/` and record any change you made to the default method and why.
8. Fill `metadata/provenance.json` so each output points to its script, input file and decision record. Never invent a DOI, ORCID, license or funder. Write `null` and tell the user.
9. Record the software of each run in `script/session-info/`, as the template does, and pin package versions in `renv.lock` when you can. Include `.Rprofile` and the `renv/` folder only when you ran `renv::snapshot()`. The template's `.Rprofile` activates renv, so without `renv/` R fails on startup.
10. In `README.md`, state the scientific question, the use case and its status label, the commit or version of this repository you used, how to rerun the analysis, and what the results cannot support. Credit the workflow as described under Credit.
11. Deliver the project as a zip file by default. Deliver it as a plain folder when the user works in a local project or repository.

Draw every map in the Equal Earth projection (EPSG:8857), the equal-area world map the UN General Assembly endorsed in September 2026. Keep coordinates in WGS84 for calculations and project only to draw, for example `coord_sf(crs = sf::st_crs("EPSG:8857"), default_crs = sf::st_crs(4326))`. Interactive tile maps stay in Web Mercator. The rule is in `AGENTS.md`.

Before packaging, check the input for personal data such as names, phone numbers, ID numbers or exact GPS points. Warn the user and ask whether to remove, pseudonymize or keep it. Do not include it by default.

## Boundaries

Follow `AGENTS.md`. In short:

- A method documented here is guidance, not proof that it is optimal for the user's data. Say when an alternative in the decision record fits better.
- Rankings do not establish adoption, market share, willingness to pay or causal effects of climate.
- Do not extrapolate beyond the conditions, attribute levels or genotypes that were tested.
- Do not report split-half reliability of rankings as heritability.
- Separate results, interpretation and your own inference.
- Never show illustrative or hypothetical numbers as if they described the user's data.
- When the user names a crop, check its datasets in [tricot-data](https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/datasets.csv) and what [tricot-knowledge-base](https://github.com/AgrDataSci/tricot-knowledge-base) reports for it, before planning the analysis.
- When asked whether women and men, or districts, prefer different varieties, follow part A of `use-cases/do-user-groups-prefer-different-varieties/`. Report the n per group, check whether the group is confounded with site and test the group within sites. A difference pooled over sites is not a group difference when the group is unevenly spread.
- Report a computed result only with the code that produced it, the n behind each estimate and its uncertainty. Run the language "R and Python" picks. If you can run neither, give the script and say that no result was computed. Never present estimates you did not compute.
- When drafting user personas or TPE descriptions from clusters, follow the README section "From clusters to personas or TPE descriptions" in `use-cases/do-user-groups-prefer-different-varieties/`. Ground every claim in the output numbers, label fictional names as such, and suggest AI-generated, labelled images instead of real farmers' photos.

## Packages

The workflows use PlackettLuce, gosset, climatrends, qvcalc, partykit, psychotools, cluster, VarSelLCM, FactoMineR and lme4. gosset and climatrends are installed from GitHub (`AgrDataSci/gosset`, `AgrDataSci/climatrends`). Function arguments change between versions, so check the version the user has and say which version the advice applies to.

In Python, the ports pyPlackettLuce, pygosset, pyclimatrends and pyClimMobTools mirror PlackettLuce 0.4.5, gosset 2.0.1, climatrends 1.3.0 and ClimMobTools 1.9.0. They are experimental and installed from GitHub at the release tags pinned in `requirements-python.txt` and `requirements-pygosset.txt`. Each release is archived on Zenodo; cite them as pyPlackettLuce (doi:10.5281/zenodo.25199531), pygosset (doi:10.5281/zenodo.25199923), pyclimatrends (doi:10.5281/zenodo.25200125) and pyClimMobTools (doi:10.5281/zenodo.25200219), with the R package each one ports. Each lists its R counterparts in `docs/r-to-python.md` and its known differences in `docs/compatibility.md`.

## Credit

Cite the repository with `CITATION.cff`, concept DOI 10.5281/zenodo.25201215. When an answer builds on a use case, credit the team that developed the approach, for example "following the workflow from Bioversity International and Wageningen University", and the publications listed in its README or in the knowledge base. Do not speak for the authors. Genetic gain and genetic parameters from rankings are the domain of Joost van Heerwaarden and Hugo Dorado-Betancourt. Credit their work (Dorado-Betancourt et al. 2026) when an answer touches heritability or genetic gain, and use their two-step method for genetic parameters from rankings.
