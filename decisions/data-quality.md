# Quality of measured yield and farmer rankings

Status: draft rationale prepared with Kauê de Sousa (Bioversity International), 2026-12-05, from a review of trials that hold both farmer rankings and plot weights. Not yet reviewed by him or by the domain leads. This is not independent validation of cited studies or software.

## The question

A trial that holds a farmer ranking of yield and a weighed harvest of the same plots has two records of one harvest, made by different people. That allows a direct test of data quality. The same checks tell an analyst what to do with zero weights, lost plots and rankings that contradict the scale, before any model is fitted.

## Default approach

- **A zero weight is never a yield.** Where every plot weight of a farm is zero, the farm was not harvested. Treat its weights as missing and report the count of such farms as an outcome of the season. A median computed with these zeros describes no plot.
- **A lost plot is a missing plot.** A zero weight on a farm where another plot was harvested marks a lost plot. It has no yield. Confirm it with the plant count at harvest and with the plots the farmer reported as lost, where the trial has them.
- **The rank of a lost plot comes from the form.** A tricot form asks which plot is best and which is worst, and the third plot becomes the middle one. When a plot is lost, the farmer names best and worst among the two that remain and the lost plot takes the middle rank. That rank is not a judgement. Drop every ranking the lost plot received at harvest, for all traits, and keep its rankings from earlier collection moments.
- **Two plots are a valid comparison.** A farm that lost one plot stays in the analysis as a pairwise comparison of the two harvested plots. Plackett-Luce handles rankings of different lengths, so no farm is discarded for a lost plot. A farm that keeps one plot has no ranking at harvest.
- **Check the ranking against the scale.** Compute Kendall tau between the yield ranking and the plot weights within each farm, and average over farms with a bootstrap interval. Report beside it the share of farms that ranked the heaviest plot first, against the one third expected by chance. Report per trial and season, never pooled only.
- **Read agreement by the size of the gap.** Group pairs of plots by the ratio of the heavier to the lighter weight. Agreement that rises with the ratio is the mark of sound data, since neither a farmer nor a scale on a small plot can order two plots that are nearly equal. Lower agreement in a season with small gaps is not a quality problem.
- **Fully reversed rankings.** Count the farms where the ranking is the exact opposite of the weights. A share of one or two in a hundred is ordinary. A higher share in one trial points to a slip at data entry, where best and worst or the plot labels were exchanged. The data cannot say which record is wrong, so flag these farms, never flip them, and run the analysis with and without them. A correction needs the paper record of the field team.
- **What the yield ranking means.** A ranking of yield can include more than the weighed product. Test it with a rank-ordered logit model of the yield ranking on the plot weight and on the farmer's rankings of other traits, such as fodder or haulm. Test whether farmers judge yield per plant by adding the plant count. Report what the model finds and do not assume either.
- **The account that entered the data.** Where the raw records keep the account that submitted each form, test whether accounts differ in agreement, in reversed rankings, in the plot ranked best, in plot weight and in the rounding of weights. Compare each account with the other accounts of the same district, by permuting within districts, since an account usually works in one place. Use the account only as a pseudonymous grouping. The date of submission against the date of harvest shows whether forms were typed from paper, in which case the account is the person who typed and may not be the person who visited.
- **Order of the plots on the form.** Compare the share of farms that ranked plot A, B and C best with the share where each was the heaviest. A small edge for the first plot named is common in surveys. Random allocation of entries to plots shares it among entries, so it does not bias their order.
- **Weights as measurements.** Estimated weights tend to be round numbers. Report the share of weights that are multiples of 10 g and of 100 g, and the correlation between the plant count and the weight. Where a weight was recorded in two collection moments, count it once and report how often the two values differ.
- **Level and comparison are separate claims.** On a small plot a few grams on the scale move the yield per hectare by tens of kilograms, and plot areas reported by farms contain errors. The comparison of the three plots of a farm shares the scale, the day and the person, and stays sound when the level is uncertain. Say which of the two a result rests on.
- **Failed harvests and weather.** Test weather as an explanation at plot level, with daily data counted from the planting date of each farm and the indices of climatrends, as [climate and environment](climate-environment.md) requires. Totals for a district and a season can hide what plot-level windows show. Bootstrap over districts, since failed farms come in clusters. Report the share of farms that failed without any sign of drought, so weather is not given more than its part.
- **Collection moment names.** The harvest moment carries different names between seasons of one programme, and weights can sit in a second moment for the technician. Select the rows by trait and by the observer, never by one moment name, and report which moments were used.

## Reporting a quality review

- State each issue with its reach, meaning how many farms, in which seasons, and where it does not occur. An issue found in one trial is not a property of the method or of the other trials.
- Give the explanation the data support, and say when it is a fit and not a test. Most explanations lie in logistics, the growth of a field team, the design of the form or the season.
- Keep the limitations. A reader who finds an unstated weakness judges the whole harder.

## Alternatives

- Genetic correlation between ranking-based and yield-based estimates, and heritability from each, following Dorado-Betancourt et al. (2026). This compares the two sources at the level of entries, where the checks above work at the level of farms.
- Farmer-measured yield by volume as a cheaper record than a weighed harvest, following Nabateregga et al. (2025). It was tested for common bean on larger plots and awaits tests for other crops.
- Weighing on a sample of farms with the best trained technicians, with rankings on every farm. The balance between plot size, inclusion of farmers with little land and precision of the weight is an open design question.

## What the results cannot support

- Agreement between ranking and weight shows consistent records. A farmer may have seen the harvest weighed, so the two are not fully independent, and agreement is not proof that each yield per hectare is exact.
- A difference between accounts is not a difference between people. An account and the villages it covers cannot be fully separated.
- A model of the yield ranking on other trait rankings shows association. A farmer who likes a variety tends to rank it high on every trait.
- A link between dry spells and failed harvests does not exclude disease, pests, livestock or a harvest taken before the visit, which leave the same pattern at village scale.
- None of these checks validates a trial without both a ranking and a weight. For those, the lost plot rule still applies through the plots reported as lost.

## Open questions

- Whether the two remaining ranks of a farm with a lost plot are stored as recorded or recoded, and how the trial files mark a lost plot. This belongs to the data managers of tricot-data.
- The threshold that makes a reversed ranking a flag. A reversal between nearly equal plots is not evidence of an error.
- Whether conditional questions in the form, asking first whether a plot was harvested or whether drought or a pest occurred, remove these patterns at the source.
- A use case with synthetic data and tests for these checks. None exists yet.

## Sources

- [Dorado et al. 2026, TAG](https://github.com/AgrDataSci/tricot-knowledge-base/blob/main/papers/dorado-2026-tag.md)
- [Nabateregga et al. 2025, European Journal of Agronomy](https://github.com/AgrDataSci/tricot-knowledge-base/blob/main/papers/nabateregga-2025-eja.md)
- [de Sousa et al. 2023, JOSS, climatrends](https://github.com/AgrDataSci/tricot-knowledge-base/blob/main/papers/desousa-2023-joss.md)
