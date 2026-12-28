# Flame 3.0.1

Release used for the validation reported with the manuscript.

## Corrections that change results
- **Enrichr**: results are requested by the ID of the uploaded list and every answer is checked. Before, a run whose upload Enrichr refused could show the results of the list analysed before it in the same worker process.
- **Expression correlation**: below 50 samples, Spearman and Kendall P-values are those of `cor.test`. The Spearman approximation used before gave P-values that were too small in small studies.
- **Comparison of runs**: agreement, consensus rank, majority and pairwise statistics count only the runs that searched a term's annotation source. A run that searched and found nothing can be compared and counts as a miss.
- **Reactome**: term coverage is counted in Reactome entities, and fold enrichment is no longer shown, because it cannot be calculated from what Reactome reports. Entity counts are kept out of term sizes in comparisons.

## Wording
- Fisher's combined P-value is labelled exploratory: runs of the same list are not independent tests.

## Known limitations
- Enrichr and Reactome cannot use a custom background.
- With a custom background, g:Profiler's default correction in Flame changes from FDR to Bonferroni; choose FDR to compare backgrounds.
- The robustness check uses all MSigDB genes as its universe and has no background option.
