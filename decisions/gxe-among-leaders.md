# Genotype by environment interaction among the leading varieties

Status: draft rationale prepared with Kauê de Sousa (Bioversity International), 2026-12-21, from the analysis of the amaranth and okra tricot trials of the World Vegetable Center and a question raised by Jacob van Etten. Not yet reviewed by the domain leads. This is not independent validation of cited studies or software.

## The question

A test of genotype by environment interaction (G x E) over all varieties asks whether any variety changes its worth between environments. A recommendation rests on a narrower question. Do the varieties a programme would recommend change places? A change among varieties nobody would recommend counts as much as a change among the leaders in the broad test, and a change between two leaders can be lost among many varieties. The use case `do-the-leading-varieties-change-across-environments` asks the narrow question.

## Default approach

- **Set the environments before looking at the rankings.** Seasons, sites, agroclimatic zones or climate clusters (see [climate and environment](climate-environment.md)). Each participant belongs to one environment.
- **Fix the top set before testing.** The first k varieties of one Plackett-Luce model of all rankings, among the varieties ranked in every environment. This choice does not use the environments, so the test that follows is a fixed test. The alternative rule takes the leader of each environment with the leader of the pooled model. That set depends on the environments, so its test must choose the set again in every permutation.
- **Keep every ranking.** Do not cut the data to the rankings that hold the leaders. The other varieties stay in the model and help to estimate the worth of the leaders, since most triplets hold one leader at most.
- **Compare two models by likelihood ratio.** In the null model each variety of the top set has one worth for all environments and every other variety has its own worth in each environment. The alternative is one model per environment. G x E among the other varieties is in both models and does not enter the deviance, and neither does a shift of the whole top set against the others, since it changes no rank inside the set. With every variety of the set ranked everywhere the degrees of freedom are (k - 1) x (environments - 1).
- **Get the P-value from the design.** With one ranking per participant and a fixed top set the chi-squared P-value holds. With several traits per participant, rankings of one person are not independent, so permute environment labels among participants, each keeping all their rankings. Permute within trials when trials and environments overlap, so that trial effects stay fixed.
- **Adjust across traits.** Holm's adjustment across the traits tested for each size of top set.
- **Show the order.** Report the log-worth of the top set in each environment and the probability that a participant prefers one leader to another. A test says whether the order changes, the table says how.
- **Run the broad test beside it.** The test over all varieties with the same permutations. The two answer different questions and a programme needs both.
- **Measure power on the design.** Simulate rankings on the varieties each participant actually received, with G x E of standard deviation tau given to the first two, three or five varieties only, and with none to measure the size. Report power for top sets of each size and for the test over all varieties.
- **A tree can be tested on the top set.** `pltree(..., parm = top)` restricts the instability tests to the parameters of the top set, with the reference variety outside it. It finds covariates along which the leaders change places and ignores those along which only other varieties move. Fit it beside the usual tree.

## Calibration

- **The first design failed.** A null model in which every variety had one worth for all environments, against a model in which only the top set varied, reacted to G x E among the other varieties. In rankings simulated on the amaranth and okra designs with change only outside the top set, it rejected in 40% and 20% of the runs, and it was replaced before any result was read. The default above lets the other varieties vary in both models. The synthetic scenario `others` in the use case checks this, and the R tests fail if the top-set test reacts to it.
- **Size.** In the okra and amaranth trials the share of simulations with P < 0.05 under no G x E was 2% to 12% across designs, close to nominal for most and above it for the smallest designs, where the chi-squared approximation is weakest. Prefer permutation P-values for small designs.
- **Power falls with fewer varieties.** The intuition that a narrow test is more sensitive to a change among the leaders did not hold. With tau = 0.3 given only to the first two genotypes, power for amaranth germination (1,008 farmers) was 0.42 for the first two, 0.62 for the first five and 0.70 for all genotypes. For okra plant survival (484 farmers) it was 0.28, 0.35 and 0.30. Leaders are close, the data misidentify them, and two varieties carry few rankings. The narrow test answers the right question, not a more powerful one.
- **Permute on P-values, not deviances.** The degrees of freedom can change between permutations. The leaders rule can pick sets of different sizes, and a variety ranked in some environments only reaches more of them once labels are shuffled, which adds parameters. A deviance from a permutation with more degrees of freedom is larger by construction. In the okra example the test over all varieties for germination gave a chi-squared P = 0.06 and a permutation P = 0.44 when deviances were compared. The use case compares chi-squared P-values on the log scale, which orders permutations the same way when the degrees of freedom are fixed.
- **Trees depend on row order when a covariate has few distinct values.** The score tests of `pltree` keep the data order among tied values. In the okra data an index with eight values split in some row orders and not others. Check a split by refitting in random row orders before reporting it.

## Alternatives

- The test over all varieties, as a model with one worth per environment against one pooled model (`gosset::likelihood_ratio` and the use case `how-does-climate-shape-performance`).
- A Bayesian hierarchical Plackett-Luce model in which each variety's deviation from its mean worth is drawn from a normal distribution with standard deviation tau. Tau measures the size of G x E rather than testing it, and a version with tau free only for the top set measures it among the leaders. Not part of the use case, since the ports lack the approximation it needs.
- A top-k model of the best choice only. It asks directly which variety participants pick first, and it drops the information in the second and third ranks.
- A factor-analytic mixed model on measured traits, where trials record them across many environments.

## What the results cannot support

- Not significant is not stable. With two or three leaders the test has little power. Report the power simulation with the test, and read a high P-value as no evidence of change, not evidence of no change.
- A change in order between environments that coincide with trials can be a trial effect (seed lot, field agent, year). Permutation within trials holds trials fixed only where trials span environments.
- A top set chosen after looking at the environments, or a k chosen to give the smallest P-value, invalidates the chi-squared P-value. Fix k before testing or use the leaders rule inside the permutations.
- Many traits, sizes and environment definitions tested on one data set give small P-values by chance. Correct for it or treat a lone small P-value as a lead.
- Rankings say which variety participants prefer, not which they would adopt or buy.

## Open questions

- Whether k should follow the number of varieties a programme can promote in a region, set before the trial, rather than a fixed two or three.
- Whether a lower minimum detectable change among the leaders can be reached by design, by giving the candidate leaders to more participants in later rounds.
- How to combine this test with the Bayesian tau once the ports support it.
