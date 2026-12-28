# Flame 3.0.1

Release used for the validation reported with the manuscript.

## Corrections that change results
- **Enrichr**: results are requested by the ID of the uploaded list and every answer is checked. Before, a run whose upload Enrichr refused could show the results of the list analysed before it in the same worker process. Drug signature requests are repeated when Enrichr is busy.
- **Expression correlation**: below 50 samples, Spearman and Kendall P-values are those of `cor.test`. The Spearman approximation used before gave P-values that were too small in small studies.
- **Comparison of runs**: agreement, consensus rank, majority and pairwise statistics count only the runs that searched a term's annotation source. A run that searched and found nothing can be compared and counts as a miss.
- **Reactome**: term coverage is counted in Reactome entities, and fold enrichment is no longer shown, because it cannot be calculated from what Reactome reports. Entity counts are kept out of term sizes in comparisons.

## Background
- Lists saved from a volcano plot, 2D plot or expression matrix, or split from a ranked list, are tested against the genes of that table by default. A warning shows when a list that may come from an experiment is tested against the whole genome, and when compared runs use different backgrounds.
- g:Profiler keeps the FDR correction when a background is chosen (it changed to Bonferroni).

## Wording
- Agreement between tools is described as descriptive, not as confirmation.
- Fisher's combined P-value is labelled exploratory: runs of the same list are not independent tests.

## Known limitations
- Enrichr and Reactome cannot use a custom background.
- Lists that are pasted, or come from TCGA, have no known measured genes: upload them as a background.
- The robustness check uses all MSigDB genes as its universe and has no background option.
