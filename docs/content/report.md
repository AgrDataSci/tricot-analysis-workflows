# Analytical workflows for product testing with users in agriculture

## Key highlights

- **Thirteen questions, one route each.** The workflows answer the questions breeding teams ask of late-stage on-farm testing, from which varieties farmers prefer to whether a variety fits the target product profile of the programme.
- **Reasoning before code.** Each question follows one of 11 decision records that state the default method, its alternatives and what the results cannot support.
- **Tested, in R and Python.** Every workflow runs on synthetic data with a known answer at each change. R is the source of truth, and 12 workflows carry a Python translation checked against 130 reference outputs of R, so AI assistants without R give the R results. The Python ports are released with this deliverable.
- **Across data sources.** The workflows join farmer rankings with station trials, lab measurements, daily weather, household covariates and target product profiles.
- **Piloted through an AI assistant.** On five groundnut trials of TARI in Tanzania, with 1,186 farmers, an assistant ran the product profile workflow in Python, checked against R. It found two varieties that farmers prefer to the commercial check and showed that farmers and the profile weigh traits differently.

## Background

Late-stage variety testing now happens with the people who will grow and eat the varieties. In the tricot approach each farmer grows three varieties drawn from a larger set and ranks them in their own field, and the rankings of many farmers combine into one ranking of all varieties (van Etten et al. 2019). tricot stands for triadic comparison of technology options. The Plackett-Luce model turns these rankings into the probability that farmers prefer each variety (Turner et al. 2020).

Turning rankings into an advancement decision takes a chain of choices. The analyst picks the reference variety and the measure of uncertainty, decides how to treat traits that move together, how to form and test groups of farmers, which weather windows to use and how to link the rankings with station or lab data. Each choice has defensible alternatives, and each limits what the results can claim. For about ten years Bioversity International and its partners made these choices in project scripts written for one dataset under deadline. The scripts produced published studies but did not record why a method was chosen or what the results could not say.

AI assistants now write much of this code. Without a curated source they write plausible code from general knowledge, and given old scripts they copy them, mistakes included. Most of them also cannot run R, the language of the methods.

## Objective

This paper describes tricot-analysis-workflows, the analysis layer of maniva (de Sousa et al. 2026), and reports Deliverable 4 of the package AI Phenotyping Recommender for Late-Stage Breeding of the CGIAR Digital Transformation Accelerator, a functional AI-powered breeding tool for late-stage variety testing across data sources. It sets out what the workflows hold, how an AI assistant uses them, a pilot on open groundnut trials in Tanzania and where the repository lives.

## What the workflows hold

The repository starts from the question, not from a method name. Each of its 13 use cases is a self-contained R project with synthetic data, tests, a Python translation and a README that states the inputs, the approach and what the results cannot support (Table 1).

| Question | Data it joins |
|---|---|
| Which varieties do participants prefer? | Farmer rankings |
| How many participants do we need? | Farmer rankings, response rates |
| Which traits drive overall preference? | Farmer rankings of several traits |
| Do different groups of users prefer different varieties? | Rankings, household and site covariates |
| How do climate and environment shape performance? | Rankings, planting dates, daily rainfall and temperature |
| Do on-farm and on-station results agree? | Rankings, station plot data |
| Which measured traits explain preference? | Rankings, lab or station measurements |
| Are rankings repeatable within segments? | Rankings, market segments or envirotypes |
| Is this variety a breakthrough product? | On-farm yield, farmer rankings |
| Does this variety fit the target product profile? | Rankings, GloMIP target product profiles |
| Which product concept do consumers prefer? | Consumer rankings, concept attributes |
| Can heterogeneous trials be combined? | Trials with different metrics, daily weather |
| Can farmer ratings be analysed as rankings? | Likert scores, rater covariates |

*Table 1. The 13 use cases and the data sources each joins. A 14th question, on the quality of measured yield and farmer rankings, has a decision record and no use case yet.*

### Decision records

The 11 decision records in `decisions/` set the default for each topic, such as ranking, trait associations, socioeconomic heterogeneity, climate and environment, genetic gain, repeatability, breakthrough products, target product profiles and data quality. Genetic parameters from rankings follow the two-step method of Dorado-Betancourt et al. (2026). An assistant reads the record before it proposes a method.

### Status labels

Every use case carries one of four labels, from historical to validated against the original results. Twelve are tested on synthetic data, three of them still drafts under review. The ratings use case is reviewed but not executed, because its tree tests do not pass yet.

### The archive

The original scripts of 23 projects stay in the repository for provenance and credit. Assistants are told not to open, run or recommend them unless the user asks, since some use retired packages and hard-coded paths. The archive is left out of the release deposited on Zenodo.

## How an AI assistant uses the workflows

A user pastes the link of maniva into Claude or ChatGPT, attaches the trial data or names a trial in tricot-data, the data layer of maniva (de Sousa et al. 2025), and asks a question in their own words. No installation is needed.

1. **Route.** `SKILL.md` matches the question to a use case and a decision record.
2. **Read.** The assistant reads the decision record and the use case before it proposes a method, and asks for missing metadata such as the observer, units or planting dates.
3. **Run in R or Python.** The assistant checks once whether R is there. Otherwise it installs the Python ports pyPlackettLuce, pygosset and pyclimatrends (de Sousa 2026a, 2026b, 2026c) at the commits pinned in the repository, runs the parity test and then the Python translation. It reports the result as a Python translation of the R workflow, checked against R, with the port versions.
4. **Report.** The answer gives the status label, the n behind each estimate, its uncertainty and what the results cannot support, and credits the team and the publications behind the method.

R stays the source of truth. A change starts in R and its decision record, the R reference outputs are regenerated, and only then is the Python updated until its parity test passes. Python never carries a step that R lacks. GitHub Actions runs the R tests, the analysis and the parity tests of every use case at each change. pyClimMobTools (de Sousa 2026d) reads ClimMob projects directly, so an assistant can start from the trial platform itself. Each port mirrors its R package, PlackettLuce (Turner et al. 2020), gosset (de Sousa et al. 2023), climatrends and ClimMobTools, and is tested against values computed in R.

## Pilot, groundnut in Tanzania

We ran the product profile workflow the way a breeding team would, through an AI assistant. The data are the five groundnut trials of the Tanzania Agricultural Research Institute (TARI) in tricot-data, from 2021 to 2024-25, with overall preference from 1,186 farmers. The check is Mnanje 2009, the commercial variety grown in every season, and the profiles are TPP00413, TPP00414 and TPP00420 of the ESA groundnut breeding team in GloMIP.

### The exchange

The assistant was Claude, on 14 December 2026, with the repository at its current version. We wrote the breeder's question for this paper and shortened the answer. Every step of the answer happened in that session, and every number comes from its run.

> **Breeder.** We ran tricot trials of groundnut in Tanzania for five seasons. Which entries beat Mnanje 2009, what drives farmers' choice, and does anything fit our product profile TPP00420? https://github.com/AgrDataSci/maniva
>
> **Assistant.** Your question is about the fit to a target product profile, so I follow the use case `does-this-variety-fit-the-product-profile` and its decision record. The use case already holds your five trials, taken from tricot-data. R is not installed here, so I installed the Python ports pyPlackettLuce 0.4.5.0 and pygosset 2.0.1.0 at the commits the repository pins and ran the parity test, which passed (3 of 3). The results below are the Python translation of the R workflow, checked against R.
>
> **Beat the check.** Of the 29 entries that at least 50 farmers ranked, TARIKA 2 and Naliendele 2016 are preferred to Mnanje 2009, with a probability of 0.62 (SE 0.05, 58 farmers) and 0.58 (SE 0.04, 128 farmers). Eighteen are not distinguishable from the check and nine are less preferred (Figure 1).
>
> **What drives choice.** Grain colour (Kendall tau 0.69), marketability (0.66) and grain size (0.62) follow overall preference most closely, then yield (0.45). Disease resistance (0.13) barely relates to it (Figure 2).
>
> **Does it hold across environments.** A Plackett-Luce tree on season and agroecological zone finds no split among the 1,178 farmers with a zone, so these data give no evidence that the ranking changes across seasons or zones.
>
> **Profile gate.** No entry passes the full gate of essential traits for TPP00420. Of the 46 that fail, 37 fail on grain size, and 9 entries have too few farmers for a verdict. Naliendele 2016 fails on maturity alone. The profile weights disease resistance most (0.16), where farmers weigh it 0.03, and gives grain colour and grain size 0.11 each, where farmers weigh them 0.18 and 0.16.
>
> **What this cannot show.** Rankings say whether farmers prefer an entry to the check, not whether it meets the maturity days or seed weight of the profile. Those need station data. Rankings do not establish adoption or market share.

![Probability of being preferred to the check](output/figures/fig-beat-the-check.png)

*Figure 1. Probability that a farmer prefers each entry to the commercial check Mnanje 2009, all five seasons pooled, for the 29 entries ranked by at least 50 farmers. Bars are 95% intervals. An entry is above or below the check where its interval excludes 0.5. Plackett-Luce model with pyPlackettLuce, reliability with pygosset.*

![Kendall tau of each trait with overall preference](output/figures/fig-what-drives-choice.png)

*Figure 2. Kendall tau between each trait ranking and the overall ranking of the same farmer, with the number of farmers who ranked both in brackets. Computed with the use case's Python translation.*

### What the breeding team gets

The pilot gives three inputs to an advancement decision. Two released varieties earn their place over the check. The profile weighs traits differently from the farmers who chose among the entries, which is a point to raise with the product profile team. And the one gap that stops Naliendele 2016, maturity, is a question for station data. The run took under two minutes, with the method, the checks and the limits that the team would have applied.

## Why it matters

The workflows give breeding programmes, and the AI assistants they use, the reasoning of the people who developed the methods together with code that is tested on every change. A breeder who cannot code gets the team's method, its limits and a result she can check. An analyst gets a project she can rerun and cite. Because the Python translations give the R results, the same answer comes back whichever assistant the user prefers.

The workflows also tie the layers of maniva together. Trials come from tricot-data, weather from environment-data (Youngberg and de Sousa 2026), evidence from the knowledge base, and reports from maniva-reports, which runs these workflows to produce technical and annual reports for CGIAR. Each new trial set published in tricot-data can go through the same workflows without new code.

## Limitations

The workflows record how our group approaches these questions. They guide a breeding team's choices and do not make them. The decision records state our reasoning, not an independent validation of the methods they cite. Tests on synthetic data show that the code recovers a known answer when the model's assumptions hold, not that the assumptions hold for a given trial. No use case is yet validated against its original published results.

In the pilot, rankings say whether farmers prefer an entry to the check, not whether it meets the maturity or seed weight of a profile, which need station data. Zones before 2024-25 are assigned from the nearest site with a recorded region. Rankings do not establish adoption or market share. Finally, an assistant must follow the rules of the repository, and no code test can check that it does.

## Upcoming efforts

- **Breakthrough decisions with station data.** The breakthrough use case analyses on-farm data and tells the user to combine it with station data. Linking station trials from breeding systems will complete that decision.
- **Validation against published results.** Each use case will be run against the study it came from, to move from tested on synthetic data to validated against the original results.
- **Ratings as rankings.** The ratings use case will be fixed in R and then translated to Python.
- **Germplasm and environment by default.** Genotype identifiers shared with breeding and genebank systems, and weather from environment-data inside every use case that needs it.
- **Fewer tokens per answer.** Lighter instructions and smaller files, so assistants answer faster and at lower cost.

## Data and code availability

The workflows, decision records, tests and Python translations are at <https://github.com/AgrDataSci/tricot-analysis-workflows> under the MIT licence, with version 0.1.0 archived on Zenodo. The archive of original project scripts stays on GitHub only. The synthetic data are written by the scripts of each use case.

The pilot reads the TARI groundnut trials b22faa486952, 6cb1e0412309, 7525d0c24f31, f9d88801f7fa and c3c46a31b5cb from tricot-data under CC0 1.0. It ran with Python 3.13, pyPlackettLuce 0.4.5.0 and pygosset 2.0.1.0 at the commits pinned in the repository. `docs/script/pilot-groundnut.py` draws the figures from the outputs of the use case. Its reference check compares 1,601 values of the Python outputs on these data with the R reference of the use case, every reliability, Kendall tau, weight, index and gate verdict and the tree, and all match within 1e-6. The pooled overall reliabilities of Figure 1 come from the same function, on overall preference, which the R reference for these data does not hold. No personal data are included.

The four Python ports are released with this deliverable, each as a Python port of its R package, and archived on Zenodo (de Sousa 2026a, 2026b, 2026c, 2026d).

## References

- Daudi H, Bujiku AM, Oteng-Frimpong R, Mwololo J, Ojiewo CO, Rathore A, Das B, de Sousa K, Nabateregga M, van Etten J, Shimelis H. 2026. Analysis of genotype-by-environment interaction, farmers' preferences, and gender response in groundnut breeding in Tanzania using triadic comparison of technologies. Food and Energy Security. https://doi.org/10.1002/fes3.70228
- de Sousa K. 2026a. pyPlackettLuce. Plackett-Luce models for rankings in Python. Version 0.4.5.0. Zenodo. DOI to be added. https://github.com/AgrDataSci/pyPlackettLuce
- de Sousa K. 2026b. pygosset. Tools for data analysis in experimental agriculture in Python. Version 2.0.1.0. Zenodo. DOI to be added. https://github.com/AgrDataSci/pygosset
- de Sousa K. 2026c. pyclimatrends. Climate variability indices for ecological and crop models in Python. Version 1.3.0.0. Zenodo. DOI to be added. https://github.com/AgrDataSci/pyclimatrends
- de Sousa K. 2026d. pyClimMobTools. API client for the ClimMob platform in Python. Version 1.9.0.0. Zenodo. DOI to be added. https://github.com/AgrDataSci/pyClimMobTools
- de Sousa K, Brown D, Steinke J, van Etten J. 2023. gosset. An R package for analysis and synthesis of ranking data in agricultural experimentation. SoftwareX 22, 101402. https://doi.org/10.1016/j.softx.2023.101402
- de Sousa K, Laporte M-A, Abate L, Abdulmalik RO, Abidin E, et al. 2025. Global multi-crop agricultural trial data supported by citizen science. tricot-data. Zenodo. https://doi.org/10.5281/zenodo.17112491
- de Sousa K, Laporte M-A, Youngberg B, Cremaschi A, Chase R, Rouard M, Guignon V, van Etten J. 2026. maniva. An open commons for agricultural research. Version 1.0.0. Zenodo. https://doi.org/10.5281/zenodo.24011051
- de Sousa K, Youngberg B, van Heerwaarden J, Dorado-Betancourt H, van Etten J. 2026. Analytical workflows for product testing with users in agriculture. AI-ready reasoning from rankings to decisions. Version 0.1.0. https://github.com/AgrDataSci/tricot-analysis-workflows
- Dorado-Betancourt H, van Eeuwijk F, van Etten J, Ramirez-Villegas J, de Sousa K, Daudi H, Ndegwa M, Mendes T, van Heerwaarden J. 2026. Estimating on-farm genotypic performance and variability using ranking data. Theoretical and Applied Genetics. https://doi.org/10.1007/s00122-026-05319-1
- Turner HL, van Etten J, Firth D, Kosmidis I. 2020. Modelling rankings in R. The PlackettLuce package. Computational Statistics 35, 1027–1057. https://doi.org/10.1007/s00180-020-00959-3
- van Etten J, Beza E, Calderer L, van Duijvendijk K, Fadda C, Fantahun B, Kidane YG, van de Gevel J, Gupta A, Mengistu DK, Kiambi D, Mathur PN, Mercado L, Mittra S, Mollel MJ, Rosas JC, Steinke J, Suchini JG, Zimmerer KS. 2019. First experiences with a novel farmer citizen science approach. Crowdsourcing participatory variety selection through on-farm triadic comparisons of technologies (tricot). Experimental Agriculture 55(S1), 275–296. https://doi.org/10.1017/S0014479716000739
- Youngberg B, de Sousa K. 2026. Environmental data access for research. AI-ready tools for weather, soil and elevation. Version 0.1.0. Zenodo. https://doi.org/10.5281/zenodo.25092615
