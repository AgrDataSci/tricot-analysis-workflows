# Do different groups of users prefer different varieties?

**Status** tested-on-synthetic-data. The Python translation in `script/python/` matches R on the same data, except the default clustering step (VarSelLCM), which is R only. The worked example on cassava in Nigeria comes from the older reference run in `script/other-language/user_groups.py`, which was checked on synthetic data with the same known answers and not compared with R number by number.
**Decision record** [socioeconomic heterogeneity](../../decisions/socioeconomic-heterogeneity.md) and [ranking](../../decisions/ranking.md)
**Derived from** [archive/groundnut-tanzania](../../archive/groundnut-tanzania/) `05-data-analysis-clusters.R`, [archive/mip-concept-testing](../../archive/mip-concept-testing/) `02-clusters-identification.R`, [archive/osiris-1000farms](../../archive/osiris-1000farms/) `03-clusters-identification.R`, and the group analysis of the ClimMob report ([ClimMob-analysis](https://github.com/AgrDataSci/ClimMob-analysis) `R/44_group_analysis.R`)

## Scientific question

Do groups of users, women and men, districts, or user types built from how people farm, prefer different varieties? And is a difference between groups a property of the group, or of where the group happens to be?

## Two entry points

| You have | Use | Typical question |
|---|---|---|
| Groups designed into the study, and few covariates (gender, district, age class) | **A. Predefined groups** | Did women and men rank the varieties differently? |
| Socioeconomic, environmental or management covariates for each participant | **B. User types from covariates** | Which user types exist, and do they prefer different varieties? |

Start with A whenever gender or another designed group is in the question. Move to B when covariates exist, because a single social variable is a coarse proxy for the users a breeding programme targets (see "What the evidence says" below). Use a Plackett-Luce tree (`PlackettLuce::pltree`) instead when the question is which covariate best splits preferences.

## Input data

tricot rankings as in the ranking use case. For A, one group label and one site or district label per participant. For B, covariates measured independently of the rankings (socioeconomic, environmental, management). Record when and how each was collected.

## A. Predefined groups

### Assumptions

- Each participant belongs to one group, recorded before or independently of the rankings.
- Site or district is recorded for every participant, so the group can be tested within it.
- The data producer sampled participants in proportion to who grows the crop, so women and men need not be 50-50. Women's crops (small millets, leafy vegetables) and men's cash crops (maize, wheat) give different ratios by design. Report the ratio, do not reweight it to parity (sampling chapter by Teeken, Cairns and Zaman-Allah in [Chase et al. 2026](https://github.com/AgrDataSci/tricot-knowledge-base/blob/main/papers/chase-2026-book.md)).

### Approach

1. **Enough answers per group** (`group_eligibility()`). Unlabelled answers ("Not specified") are never compared. A group needs at least 20 valid answers of the trait analysed, the rule of the ClimMob report. Report the n of every group, including those left out.
2. **Confounding with site** (`confounding_check()`). Cross-tabulate group and site and compute Cramer's V. When women were recruited mostly in some districts, any difference between women and men pooled over districts can be a difference between districts. A V above 0.3 is flagged.
3. **Simplest test.** Split the rankings by group and compare one model per group with the pooled model, with `gosset::likelihood_ratio()`. This is enough when the group is spread evenly across sites.

   ```r
   G = PlackettLuce::group(R, seq_len(nrow(R)))
   gosset::likelihood_ratio(G, split = gender)
   ```

4. **Test within sites** (`stratified_heterogeneity()`), when step 2 flags confounding. Compare one Plackett-Luce model per site with one model per site and group, by likelihood ratio and by a permutation test that shuffles group labels within each site. This is the test of the group. Sites where any group has fewer than 10 answers are left out and listed. The simplest test of step 3 is shown beside it to make the confounding visible.
5. **Worth with uncertainty** (`worth_with_intervals()`). Log-worth per group relative to a reference, with quasi-standard errors and 95% intervals, the n of the group and how often each variety was ranked in it. When quasi-variances fail the estimate is kept without a standard error and flagged.
6. **Agreement and balance** (`agreement_between_groups()`, `balanced_ranking()`). Kendall tau between the group worths and the number of top-three varieties the groups share. When the smallest group holds under 25% of the answers, report the balanced ranking beside the pooled one, as the ClimMob report does, because the pooled ranking follows the largest group.
7. **Trait by trait.** Run steps 3 to 6 on each trait, not only on overall preference. Groups often agree on the overall winner and disagree on the traits behind it.

### Interpretation

The synthetic data have two sites with opposite preferences, women concentrated in the south site and no gender effect within either site. Pooled over sites, women and men look clearly different. Within sites they do not, and the stratified test says so. With `gender_effect = TRUE` women value two varieties more in both sites, and the stratified test detects it. In the run of `script/01-analysis.R` gender and site are strongly associated (Cramer's V 0.58). Pooled over sites the gender difference looks overwhelming (deviance 100.6 on 7 df, p < 0.001, permutation p = 0.005, the smallest possible with 200 permutations). Within sites it disappears (deviance 12.8 on 14 df, p = 0.54, permutation p = 0.54). Both sites kept at least 10 answers per group. The tests check this outcome and the opposite one.

### What the results cannot support

- A group difference pooled over sites, when the group is confounded with site. Report the within-site test.
- "Women prefer variety X" from worth plots alone. With fewer than about 30 answers per group, worth plots look different when the test is not significant. Write that there are not yet enough answers to tell.
- A result for a site that was left out of the stratified test.
- Numbers without the code that produced them, the n per group and the uncertainty. An AI assistant that cannot run the code delivers the script and says that no result was computed.

## What the evidence says

- **Same ideotype, different trait weights.** Aemiro Woldeyohannes, Matteo Dell'Acqua and colleagues found that the teff varieties women and men scored highest came from different genetic backgrounds but shared one ideotype, tall, high-yielding and fast-maturing. Trait weights still differed, with women's appreciation tracking biomass and panicle weight and men's plant height and grain filling. Their women's sample was small and unevenly spread across the two sites, the design step 2 checks ([Woldeyohannes et al. 2022](https://github.com/AgrDataSci/tricot-knowledge-base/blob/main/papers/woldeyohannes-2022-elife.md)).
- **Agreement on market traits, divergence on labour.** In groundnut tricot trials across Tanzania, Happy Daudi and colleagues found women valued early maturity, ease of harvesting and ease of shelling, and men haulm yield, while both converged on tan seed colour and small to medium kernels. The differences sat in specific traits, which is why step 7 tests trait by trait ([Daudi et al. 2026](https://github.com/AgrDataSci/tricot-knowledge-base/blob/main/papers/daudi-2026-fes.md)).
- **Gender is one axis among several.** Béla Teeken, Hale Tufan and colleagues surveyed 792 cassava users in Nigeria. Women favoured gari quality traits and men productivity traits, but the gap widened in food-insecure households, shifted with household type and with who controls household resources, and varied by region. Women heading their own households weighed quality more than women living with a spouse ([Teeken et al. 2021](https://github.com/AgrDataSci/tricot-knowledge-base/blob/main/papers/teeken-2021-fsufs.md)).

The workflow lands on the last point. A test between women and men is the first check, not the conclusion. A difference, or its absence, holds for those groups in those places. When household or farm covariates exist, build user types with part B and keep gender as a covariate within the types rather than as a type of its own.

## B. User types from covariates

### Intended use

Use it to define breeding target users or to differentiate recommendations. The groups are built from covariates only, without the rankings, and the preference test comes afterwards. That keeps the test from being circular and gives groups that can be recognized in the field without knowing anyone's rankings.

It does not fit when the aim is to find whichever covariate best splits preferences. Use Plackett-Luce trees for that.

### Assumptions

- Covariates are measured before, or independently of, the rankings.
- Each participant belongs to one group.
- The clustering covariates are chosen for the decision at hand, the users you want to target. Skewed variables are log-transformed.

### Approach

1. Cluster participants on all chosen covariates, numeric and categorical together, with model-based clustering and variable selection (`VarSelLCM::VarSelCluster`). Each variable is declared relevant or irrelevant to the clusters, so a variable unrelated to the segments does not shape them.
2. Compare k = 2 to 5 and choose k by ICL, which penalizes overlapping clusters. BIC is reported as well. It tends to split a segment into similar subgroups.
3. Check the smallest cluster share (at least 10% by default) and which variables drive the partition (`variable_influence()`, see below).
4. Test whether preferences differ between clusters with `gosset::likelihood_ratio()` and with a permutation test that shuffles cluster labels and refits (200 permutations). Then test every pair of clusters (`pairwise_heterogeneity()`). Clusters that do not differ in preference need no separate recommendation, even when their profiles differ.
5. Report worth per cluster and the cluster profiles, including the variables declared irrelevant.

### Choosing a clustering method for mixed data

Socioeconomic data mix numeric variables (farm size, distance to market) with categorical ones (gender of the household head, group membership). How a method weighs them decides what the clusters mean. The workflow fits three methods on the same data and compares them. In the simulation, household head is unrelated to the segments and enters every method.

| Method | k | Agreement with true segments (ARI) | Agreement with household head (ARI) |
|---|---|---|---|
| VarSelLCM, k by ICL (default) | 2 | 0.92 | 0.00 |
| Gower distance + PAM | 2 | 0.00 | 1.00 |
| FAMD components + PAM | 4 | 0.45 | 0.52 |

- **VarSelLCM** recovers the segments and declares household head irrelevant.
- **Gower distance with PAM** gives a binary variable the same weight as a whole continuous one, so it splits participants into women and men and misses the segments. Its stability is a perfect 1.00. A hijacked partition can be perfectly stable, so stability alone cannot detect the problem.
- **FAMD followed by PAM** balances variable types, but keeping components with eigenvalue above 1 retains the household-head dimension (eigenvalue 1.00), which pulls the partition. Retaining only the leading component recovers the segments (tested), so the number of components matters.

Whatever method you use, run `variable_influence()`. It refits leaving out one variable at a time and compares the clusters with each categorical variable. It flags household head in the Gower solution (agreement 1.00 with the clusters, 0.00 after removing it). Theory still comes first. A method can show that a variable is irrelevant to the structure, not whether it matters for the decision.

### Variables with spikes, and counts

Check the distribution of every numeric covariate before clustering. A share with many zeros, a ratio that is mostly 0 or 1, or a score that takes few distinct values has a spike of identical values. A Gaussian cluster collapses on the spike with almost no variance, the likelihood rises, and BIC and ICL keep favouring more clusters. A chosen k at the upper bound of the range is the warning sign. Enter such variables as classes. Keep counts (number of crops, a diet score) as whole numbers, which VarSelLCM models as Poisson. Include k = 1 in the comparison when no clusters at all is a possible answer. The worked example below met all three.

### Alternatives

- Plackett-Luce trees (`PlackettLuce::pltree`) split on covariates using the rankings. They find groups that differ in preference but give hierarchical binary partitions that may not be actionable personas.
- Gower distance with PAM and the stability search (`cluster_search()`), for numeric covariates only or with categorical variables down-weighted.
- FAMD components with PAM (`famd_scores()`, `cluster_search(metric = "euclidean")`), retaining few components.
- Latent class ranking models estimate groups and preferences jointly.
- Covariate models of worth, when one covariate is the question.

### Interpretation

On the synthetic data (800 participants, two segments with opposite preferences, household head unrelated), ICL selects k = 2. BIC would select k = 3, splitting the subsistence segment in two. The two clusters match the true segments (adjusted Rand index 0.92), and household head is declared irrelevant. Cluster 1 (59%) has smaller farms, sells 25% of the harvest and lives farther from market. Cluster 2 (41%) has larger farms, sells 73% and lives closer. Household head is balanced in both. Preferences clearly differ (deviance 486 on 7 df, permutation p = 0.005), and the worth per cluster ranks the varieties in nearly opposite order.

A significant test means the preference structure differs. Whether the difference justifies separate recommendations depends on the worth per cluster and on whether the groups can be reached in practice.

### From clusters to personas or TPE descriptions

Once the clusters are defensible, an AI assistant can draft user personas (socioeconomic clusters) or descriptions of the target population of environments (environmental clusters) from the output files. Give it `output/cluster-profile.csv`, `output/worth-by-cluster.csv`, `output/cluster-criteria.csv` and the cluster sizes. This is also the step where an assistant is most likely to invent details, so follow these rules.

**For every persona or TPE description**

1. Ground every statement in a number from the output files. If the data do not show it, leave it out.
2. Fictional names are fine and help people remember segments, but label each persona as a fictional summary of a cluster.
3. State the cluster size, the values that distinguish it from the other clusters, and its most and least preferred varieties. The preferred varieties make a persona actionable.
4. Flag patterns that look surprising rather than smoothing them into the story.
5. Describe gender and other social variables only as far as the data go. No stereotypes.
6. Mark the result as a draft for the field team and partners to check.

**Images**

Do not pair real farmers' photos with fictional profiles. Readers attach the story to the person, and slides travel without their disclaimers. Suggest generating an illustrative image with an AI image model available to the user instead.

- Label every image as AI-generated on the slide itself.
- Never prompt for a specific real person or use a real photo as a reference.
- Ground the image in the profile (age, gender, setting) and show the crop accurately.
- Use neutral, respectful field scenes, without poverty imagery or caricature.
- Save the image prompt with the outputs so the image can be traced and regenerated.

**For TPE descriptions from environmental clusters**

- Describe each cluster with the observed ranges of its climate and soil variables, not adjectives alone.
- Say whether the clusters describe the trial sites or the target region. They describe a TPE only when the target region was characterized as well.
- Check target sites against the trial conditions with the extrapolation check in [how-does-climate-shape-performance](../how-does-climate-shape-performance/).

**Worked example, amaranth in Tanzania**

Three socioeconomic clusters from amaranth tricot trials in Tanzania, from the [tricot data](https://doi.org/10.5281/zenodo.17112491). Cluster sizes are not shown here, and a real persona must state them.

| | Cluster 1 | Cluster 2 | Cluster 3 |
|---|---|---|---|
| Women (%) | 28.7 | 8.4 | 77.5 |
| Control production (%) | 40.2 | 14.0 | 93.5 |
| Control selling (%) | 38.4 | 21.8 | 84.7 |
| Control seed exchange (%) | 40.9 | 23.2 | 91.6 |
| Age | 41.1 | 37.9 | 46.4 |
| Household size | 4.4 | 3.7 | 4.4 |
| Number of other crops | 2.5 | 2.1 | 3.0 |
| Sell amaranth (%) | 4.1 | 76.9 | 68.5 |
| Distance to market (km) | 17.9 | 38.7 | 42.1 |
| Most preferred varieties | Nguruma, AVAM1941 | AVAM2302, Nguruma | AVAM2305, Akeri, AVAM2302 |
| Least preferred varieties | AVAM2016, Madiira 2 | AVAM2304 | AVAM1941 |

A first draft described cluster 1 as "a younger male farmer for whom amaranth farming is his main activity". The data do not support that. Cluster 1 is the middle age group, not the youngest, and only 4% of its members sell amaranth, so nothing shows amaranth is the main activity. The draft also missed the most striking pattern, since cluster 1 lives closest to market but almost never sells.

A grounded rewrite reads as follows.

> **Abdallah (fictional summary of cluster 1).** Mostly men (71%), average age 41, households of about four people, growing two to three other crops. Abdallah lives closest to market of the three groups, about 18 km on average, yet almost never sells amaranth (4%). He grows it mainly for the household. Decisions on production, selling and seed exchange rest with the respondent in about 40% of households. He prefers Nguruma, then AVAM1941, and ranks AVAM2016 and Madiira 2 lowest. Open question for the field team: why do farmers this close to market not sell?

Every number in the rewrite comes from the table. The interpretive step, "grows it mainly for the household", follows from the low share selling and is worth confirming in the field.

## Worked example, cassava in Nigeria

tricot trials of 30 cassava varieties with 448 farmers in four states of Nigeria over two seasons (NextGen Cassava, IITA and NRCRI), evaluated through gari and eba, with a household survey (RHoMIS) for 268 farmers. The outcome is the choice of the best and the worst variety to replant. The data are not yet in [tricot-data](https://github.com/AgrDataSci/tricot-data), and the analysis lives in AgrDataSci/nextgen-oft-nga (`script/06-workflow-case-study`), private until the paper is out. Run with the Python port on 2026-11-21, 200 permutations. Read it with the third worked example of [are-rankings-repeatable-within-segments](../are-rankings-repeatable-within-segments/).

**Part A. The registered sex is the wrong group, the processing role is the right one.** Women processed the roots of 271 of the 334 trials registered to men, so sex does not say who judged the food. The groups are processing roles, women who process their own roots, men who do, and farmers whose roots another person processed.

| Group | Answers | Cramér's V with state | Pooled (p) | Within states (p) | States used |
|---|---|---|---|---|---|
| Processing role, 3 groups | 478, smallest 46 | 0.38 | 0.005 | 0.08 | Akwa Ibom, Benue |
| Sex of the registered farmer | 478, smallest 235 | 0.42 | 0.10 | 0.31 | all four |

- **Both groups are confounded with state**, so the test within states is the one to read. For the roles it is at the edge, and two states are left out because men who process are too few there.
- **The roles disagree on the order.** Kendall tau between their worths is -0.14 to -0.30 and they share none of their three preferred varieties.
- **The pooled ranking follows the two large roles.** Men who process hold 10% of the answers, under the 25% rule. The balanced ranking puts another variety first.
- **Trait by trait, most differences are location.** Of 60 traits, 10 differ between roles pooled over states, 3 within states, and none after Holm adjustment.

**Part B. The clustering finds the roles again, and no household types.** One row per farmer. Market orientation, control of income and poverty likelihood entered as three classes each because of spikes, diet score and crop and livestock diversity as counts, household size on the log scale.

| Covariates | k by ICL | k by BIC | Relevant | Irrelevant |
|---|---|---|---|---|
| Seven household indicators | 1 | 3 | none | all seven |
| The same, with sex and own processing | 2 | 3 | sex, own processing, control of income, household size | market orientation, poverty likelihood, diet, crop and livestock diversity |

- **The first run was wrong.** With the indicators entered as numbers, ICL chose five clusters, the upper bound, each sitting on a spike. See "Variables with spikes, and counts".
- **Household indicators alone give no user types.** ICL is highest for one cluster. k-means on the same indicators gives partitions that are stable (0.84) and can be named, which shows again that stability does not make groups real.
- **With sex and own processing, two types.** One is 98% women, and 93% of it process their own roots. The other is 98% men, and 88% of it rely on another processor. `variable_influence()` flags sex and own processing as driving the partition, which is the structure wanted here. The types do not follow state (adjusted Rand index 0.07).
- **The types miss part of the preference signal.** They do not differ in preference pooled (p = 0.44) and do within states (p = 0.03). The three roles of part A, which keep men who process and women who do not apart, differ pooled (p = 0.005). Groups designed from how the work is done did better here than groups found in the covariates.

Limits of this example. The port was not compared with R on these data, and `cluster_varsel()` in Python reimplements the model of VarSelLCM with its own search. 200 permutations give a smallest p of 0.005. Permutations shuffle answers, and 192 farmers took part in both seasons. Part B covers 318 of the 478 answers.

## Limitations

- Group tests depend on the site labels. A group confounded with an unrecorded factor (market access, ethnicity, recruitment route) cannot be separated from it.
- Clusters depend on the covariates chosen and on their scaling. Report both.
- Stability is necessary but not sufficient. Clusters must also be interpretable and usable by the people who will act on them.
- With unbalanced cluster sizes, the smaller cluster's worth estimates are less precise.

## Files

- `script/helper/functions.R` holds the documented functions.
- `script/01-analysis.R` is the workflow, part A then part B. Open the `.Rproj` file and run it, or run `Rscript script/01-analysis.R` from this folder.
- `script/helper/simulate-data.R` simulates two segments with different covariates and preferences (`simulate_tricot()`, part B), and gender confounded with site (`simulate_known_groups()`, part A).
- `script/other-language/user_groups.py` is a Python port of the functions, for complete rankings of three items without ties. `test_user_groups.py` holds its checks on synthetic data, run with `python3 script/other-language/test_user_groups.py`.
- `tests/` holds the tests, run with `Rscript tests/run-tests.R`.

## In Python

The R script is the source of truth. `script/python/` translates it function by function with [pyPlackettLuce](https://github.com/AgrDataSci/pyPlackettLuce) and [pygosset](https://github.com/AgrDataSci/pygosset), for people and AI agents that cannot run R.

```sh
pip install -r ../../requirements-python.txt
pip install --no-deps -r ../../requirements-pygosset.txt
python3 script/python/01-analysis.py
python3 -m pytest tests/test_python_parity.py
```

- `script/python/functions.py` and `script/python/01-analysis.py` mirror the R functions and workflow.
- The Python workflow reads `data/synthetic-tricot.csv` and `data/synthetic-known-groups.csv`, which `tests/make-reference.R` writes, because NumPy cannot reproduce R's random numbers.
- `tests/make-reference.R` writes the R outputs to `tests/reference/`. `tests/test_python_parity.py` checks that Python gives the same eligibility, confounding, stratified and pooled tests, worth with quasi-standard errors, agreement, balanced ranking, Gower and PAM search, FAMD scores (up to sign), variable influence, preference tests, worth per cluster and profiles as R, to 1e-6.
- Permutations and resamples take NumPy draws by default, so p-values and stability differ from R within sampling error. The functions accept `perms` and `draws`, and the parity test passes them the ones R drew, so they agree exactly.
- The default clustering, `cluster_varsel()` with VarSelLCM, has no Python port and raises an error. On the synthetic data the Python workflow reads the labels R wrote to `tests/reference/varsel-labels.csv`. On new data, run that step in R, or report that it was not run. The comparison with the simulated segments is left out, since it needs the segments R keeps as an attribute.
- Gower distance, PAM and FAMD are written out in `functions.py` to match the R packages cluster and FactoMineR, and the parity test checks them.
- `script/other-language/` holds an older Python reference run, written before the ports. It is not a checked translation.
- A change goes into R first. Then run `Rscript tests/make-reference.R`, commit the reference files, and update the Python until the parity test passes. The R test fails while the committed reference is out of date.
