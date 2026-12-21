<!-- badges: start -->
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25201215.svg)](https://doi.org/10.5281/zenodo.25201215)
[![Use cases](https://github.com/AgrDataSci/tricot-analysis-workflows/actions/workflows/use-cases.yml/badge.svg)](https://github.com/AgrDataSci/tricot-analysis-workflows/actions/workflows/use-cases.yml)
[![ProjStatus](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![Lifecycle](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![License](https://img.shields.io/badge/license-MIT-blue.svg)](https://github.com/AgrDataSci/tricot-analysis-workflows/blob/main/LICENSE)
<!-- badges: end -->

<a href="https://github.com/AgrDataSci/maniva"><img src="docs/maniva-logo.svg" alt="Part of maniva" height="64" align="right"></a>

# Analytical workflows for product testing with users in agriculture

*From rankings and measurements to breeding and product decisions*

> Kauê de Sousa, Brayden Youngberg, Joost van Heerwaarden, Hugo Dorado-Betancourt, Jacob van Etten

The main analytical approaches used at Bioversity International and Wageningen University for tricot and on-farm ranking data, written so that researchers and AI agents can follow how we get from observations to scientific conclusions.

This repository is the analysis layer of [maniva](https://github.com/AgrDataSci/maniva). The other layers answer what we know ([tricot-knowledge-base](https://github.com/AgrDataSci/tricot-knowledge-base)), what we observed ([tricot-data](https://github.com/AgrDataSci/tricot-data)) and how standard ClimMob reports are produced ([ClimMob-analysis](https://github.com/AgrDataSci/ClimMob-analysis)). This one explains how we reason with the data and why.

## Use it

You need no installation and no code.

1. Copy the maniva link.
   ```text
   https://github.com/AgrDataSci/maniva
   ```
2. Paste it into Claude or ChatGPT, on the website or the phone app. These are the assistants we test maniva with. Gemini and Copilot give weaker answers for now, and others such as DeepSeek are untested. If you try one, [tell us how it went](https://forms.gle/iJqjqCWhWVify6mH6).
3. Ask your question in your own words, for example "Do women and men prefer different varieties in my trial?"

Attach your trial data, or name a crop or trial from tricot-data. The assistant uses the team's method for the question, runs it, shows the code and says what the results cannot show. To keep the answer to the analysis methods, paste this repository's link instead, `https://github.com/AgrDataSci/tricot-analysis-workflows`. The [glossary](https://github.com/AgrDataSci/maniva/blob/main/GLOSSARY.md) explains words such as use case, decision record and Plackett-Luce model.

**AI assistants.** Read [`AGENTS.md`](AGENTS.md), then [`SKILL.md`](SKILL.md).

## About 1000FARMS

1000FARMS is the Africa-wide on-farm trial network behind most of the data these workflows were built on. It runs decentralized on-farm testing with the tricot approach and ClimMob, with CGIAR centres and national agricultural research and extension systems (NARES), and it continues the development of [ClimMob](https://github.com/AgrDataSci/tricot-knowledge-base/blob/main/papers/quiros-2024-compag.md). The team also refers to tricot trial data from before the project as 1000FARMS data, since it comes from the same network.

These workflows record how researchers at Bioversity International and Wageningen University analyse that data, so partners and AI assistants can reuse the reasoning, not just the code. The trial data are published in [tricot-data](https://github.com/AgrDataSci/tricot-data) and the evidence base in [tricot-knowledge-base](https://github.com/AgrDataSci/tricot-knowledge-base).

## How to use this repository

Start from your scientific question, not from a method name.

| Your question | Use case | Decision record |
|---|---|---|
| Which varieties do participants prefer, and how sure are we? | [which-varieties-do-participants-prefer](use-cases/which-varieties-do-participants-prefer/) | [ranking](decisions/ranking.md) |
| How many participants do we need? Is the response rate enough? | [how-many-participants-do-we-need](use-cases/how-many-participants-do-we-need/) | [ranking](decisions/ranking.md) |
| Which traits drive overall preference? | [which-traits-drive-preference](use-cases/which-traits-drive-preference/) | [trait associations](decisions/trait-associations.md) |
| Do different groups of users prefer different varieties? | [do-user-groups-prefer-different-varieties](use-cases/do-user-groups-prefer-different-varieties/) | [socioeconomic heterogeneity](decisions/socioeconomic-heterogeneity.md) |
| How do climate and environment shape performance? | [how-does-climate-shape-performance](use-cases/how-does-climate-shape-performance/) | [climate and environment](decisions/climate-environment.md) |
| Do the leading varieties change places between environments, beyond G x E among all varieties? (draft, tested on synthetic data) | [do-the-leading-varieties-change-across-environments](use-cases/do-the-leading-varieties-change-across-environments/) | [G x E among the leading varieties](decisions/gxe-among-leaders.md) |
| Do on-farm and on-station results agree? Is preference heritable? | [do-on-farm-and-on-station-results-agree](use-cases/do-on-farm-and-on-station-results-agree/) | [genetic gain](decisions/genetic-gain.md) |
| Which measured traits (lab or station) explain preference? | [which-measured-traits-explain-preference](use-cases/which-measured-traits-explain-preference/) | [trait associations](decisions/trait-associations.md), [genetic gain](decisions/genetic-gain.md) |
| Are rankings repeatable, and more so within market segments or envirotypes? (draft, tested on synthetic data) | [are-rankings-repeatable-within-segments](use-cases/are-rankings-repeatable-within-segments/) | [repeatability of rankings](decisions/repeatability.md) |
| Is this variety a breakthrough product, with at least 25% more yield than the check? (draft, tested on synthetic data) | [is-this-variety-a-breakthrough-product](use-cases/is-this-variety-a-breakthrough-product/) | [breakthrough products](decisions/breakthrough-product.md) |
| Does a variety fit the target product profile of the breeding programme? Which entries pass the profile gate, and do profile priorities match what drives farmers' choice? (draft) | [does-this-variety-fit-the-product-profile](use-cases/does-this-variety-fit-the-product-profile/) | [target product profiles](decisions/product-profile.md) |
| Which product concept do consumers prefer? | [which-product-concept-do-consumers-prefer](use-cases/which-product-concept-do-consumers-prefer/) | [consumer and concept testing](decisions/consumer-concept-testing.md) |
| Can trials with different measurements and designs be combined into one analysis? | [can-heterogeneous-trials-be-combined](use-cases/can-heterogeneous-trials-be-combined/) | [data synthesis](decisions/data-synthesis.md) |
| Can farmer ratings (scores on a short scale) be analysed as rankings? | [can-farmer-ratings-be-analysed-as-rankings](use-cases/can-farmer-ratings-be-analysed-as-rankings/) | [data synthesis](decisions/data-synthesis.md) |
| Are the measured yield and the farmer rankings of a trial reliable? What do zero weights, lost plots and reversed rankings mean? (decision record only) | none yet | [quality of measured yield and farmer rankings](decisions/data-quality.md) |

---

*The rest of this page is for people who work with the files and code directly.*

## Structure

- `decisions/` holds the methodological decision records. Each states the default approach, the alternatives, and what the results cannot support.
- `use-cases/` holds generic, question-first workflows with synthetic data and tests. Each use case is its own RStudio project and follows the layout of [template-repo-data-analysis](https://github.com/AgrDataSci/template-repo-data-analysis) (`data/`, `script/`, `output/`), plus `tests/`. New use cases start from `use-cases/_template/`.
- `SKILL.md` lets AI assistants use these workflows without cloning the repository. It routes each question to a use case and decision record. `llms.txt` lists the core files.
- `docs/` holds a short software paper and a working paper for CGSpace on the CGIAR Digital Transformation Accelerator. `CHANGELOG.md` records each release.
- `archive/` holds the original project scripts from about ten years of work. They are kept for provenance and credit, are not maintained and are not a source of code to reuse. Use the use cases instead. AI assistants leave the archive alone unless the user asks for it.

## Running a use case

Open the use case's `.Rproj` file in RStudio, or set the working directory to its folder. Then

```r
source("script/01-analysis.R")   # the workflow
source("tests/run-tests.R")      # the tests
```

From a terminal, run `Rscript script/01-analysis.R` and `Rscript tests/run-tests.R` from the use-case folder. GitHub Actions runs both for every use case at each push.

The R scripts are the source of truth. A use case with a `script/python/` folder also carries a Python translation, written with the ports [pyPlackettLuce](https://github.com/AgrDataSci/pyPlackettLuce), [pygosset](https://github.com/AgrDataSci/pygosset) and [pyclimatrends](https://github.com/AgrDataSci/pyclimatrends) for people and AI agents that cannot run R. Its test, `tests/test_python_parity.py`, checks it against outputs the R workflow writes, and GitHub Actions runs it too. Every use case has one except `can-farmer-ratings-be-analysed-as-rankings`, whose R tests do not pass yet. [pyClimMobTools](https://github.com/AgrDataSci/pyClimMobTools) reads ClimMob projects in Python and is pinned with the other ports. The section "In Python" of each use-case README says what the translation cannot reproduce exactly.

## Status labels

Every use case carries one label.

- **historical** means the code was used in a past analysis and has not been reviewed since.
- **reviewed-not-executed** means the code and reasoning were reviewed but not run. GitHub Actions still runs it, but a failure does not stop the other use cases from passing.
- **tested-on-synthetic-data** means the workflow runs and passes its tests on synthetic data.
- **validated-against-original-results** means the workflow reproduces the results of the original study.

## Guidance, not prescription

These workflows document how our team has approached particular questions. They are methodological guidance, not mandatory procedures, and they do not prove that a method is optimal for every question. Users and AI agents should check the assumptions, consider the alternatives, and adapt the analysis to their own question and data. AI agents should also read [AGENTS.md](AGENTS.md).

## Authors

- Kauê de Sousa, Bioversity International
- Brayden Youngberg, Bioversity International
- Joost van Heerwaarden, Wageningen University
- Hugo Dorado-Betancourt, Wageningen University
- Jacob van Etten, Bioversity International

## Citation and license

Cite this repository using [CITATION.cff](CITATION.cff). Code and documentation are released under the [MIT License](LICENSE).


