# Changelog

This file records every release and every correction. Corrections never replace past content silently. Each entry under Corrections says what changed, why, and which commit changed it.

Changes made before this file existed are recorded in the [commit history](https://github.com/AgrDataSci/tricot-analysis-workflows/commits/main).

## Unreleased

### Added

- Use case `do-the-leading-varieties-change-across-environments` and decision record `decisions/gxe-among-leaders.md`. It tests whether the first two, three or more varieties change places between environments, keeping every ranking and letting the other varieties vary in both models, with permutations among participants or within trials, the order of the leaders by environment, a tree tested on the top set, and a power simulation on the design of the data. Generalised from the analysis of the amaranth and okra trials of the World Vegetable Center. Synthetic data with three scenarios, R tests, a Python translation checked against R, and an example on the four public okra trials of tricot-data.

### Fixed

- `can-farmer-ratings-be-analysed-as-rankings` failed in the use-case check since 0.1.0. The tree on the 40 lines did not split with 48 farmers, because its instability tests need many more farmers than items, and `worth_by_node()` broke on a tree without a split. Groups set in advance are now compared with `rater_group_test()`, a likelihood ratio with permutations among farmers, and the tree runs on the families. `worth_by_node()` handles a tree without a split.

### Known limits

- In the new use case the tree tested on the top set is R only. pyPlackettLuce 0.4.5.0 accepts the argument `parm` of `pltree()` and ignores it, so the Python translation raises an error for it rather than return the tree over all varieties.

## 0.1.0 (14 December 2026)

First release, archived on Zenodo.

### Added

- 13 use cases, each a question-first R project with synthetic data and tests. They cover preferred varieties, the number of participants, traits that drive preference, user groups, climate and environment, on-farm against on-station results, measured traits, repeatability within segments, breakthrough products, target product profiles, consumer concepts, data synthesis of heterogeneous trials and farmer ratings as rankings.
- 11 decision records in `decisions/`, each with the default method, its alternatives and what the results cannot support.
- Python translations in `script/python/` of 12 use cases, written with pyPlackettLuce, pygosset and pyclimatrends and checked against reference outputs of the R workflow by `tests/test_python_parity.py`. The R scripts stay the source of truth. The ports are pinned to their first releases (pyPlackettLuce 0.4.5.0, pygosset 2.0.1.0, pyclimatrends 1.3.0.0, pyClimMobTools 1.9.0.0), each archived on Zenodo, in `requirements-python.txt` and `requirements-pygosset.txt`. All 12 parity suites pass with them.
- `SKILL.md`, `AGENTS.md` and `llms.txt`, so AI assistants route each question to a use case and decision record and run Python by default.
- `archive/`, the original scripts of 23 projects, kept for provenance and credit. It stays on GitHub and is left out of the Zenodo deposit through `.gitattributes`.
- `docs/paper.Rmd`, a draft software paper, and a working paper for CGSpace on Deliverable 4 of the CGIAR Digital Transformation Accelerator package AI Phenotyping Recommender for Late-Stage Breeding.
- `.zenodo.json` and this changelog.

### Known limits

- `can-farmer-ratings-be-analysed-as-rankings` is labelled reviewed-not-executed. Its tree tests do not pass, so it has no Python translation yet. GitHub Actions still runs it, but its failure does not turn the run red.
- No use case is yet validated against the results of the original study.

### Corrections

None yet.
