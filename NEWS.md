# Flame 3.0.0

Release used for the validation reported with the manuscript.

## Robustness check
- It is now in the *Input* tab, under *Check a list*, instead of *Regulators & drugs*. Finished checks are listed there.

## Image export
- PDF figures are vector graphics with embedded text; before, the PDF held an image. When a figure cannot be written that way (for example, letters the PDF font does not have), it is saved as an image and Flame says so.
- UpSet plots are saved as plain SVG shapes. Before, the file held HTML, which Illustrator and Inkscape do not draw.
- Session files keep the palette of each view and the colours chosen for each chart.
- *Top terms* figure: larger text no longer puts the axis title on top of the legend.

## Corrections that change results
- **Enrichr**: results are requested by the ID of the uploaded list and every answer is checked. Before, a run whose upload Enrichr refused could show the results of the list analysed before it in the same worker process. Drug signature requests are repeated when Enrichr is busy.
- **Expression correlation**: below 50 samples, Spearman and Kendall P-values are those of `cor.test`. The Spearman approximation used before gave P-values that were too small in small studies.
- **Comparison of runs**: agreement, consensus rank, majority and pairwise statistics count only the runs that searched a term's annotation source. A run that searched and found nothing can be compared and counts as a miss.
- **Reactome**: term coverage is counted in Reactome entities, and fold enrichment is no longer shown, because it cannot be calculated from what Reactome reports. Entity counts are kept out of term sizes in comparisons.

## Volcano plot
- Genes exactly on a cut-off are now selected (p ≤ 0.05, |log2FC| ≥ 1), as in the example lists. *Leave out (>, <)* gives the earlier rule. The API takes `inclusive` (default true).

## Background
- Lists saved from a volcano plot, 2D plot or expression matrix, or split from a ranked list, are tested against the genes of that table by default. A warning shows when a list that may come from an experiment is tested against the whole genome, and when compared runs use different backgrounds.
- The robustness check uses the background of the enrichment it checks: that of the list's latest run, else the measured genes of the list. The background can be changed, and is shown with the result. Before, it always used all MSigDB genes.
- g:Profiler keeps the FDR correction when a background is chosen (it changed to Bonferroni).

## Figures
- *Aa Text* now also styles colour bars, legends of networks and circos plots, names and notes inside the plot, and chord, hive, circos and UpSet plots. Larger text makes its own room; legends no longer cover axis titles.
- The *Image* dialog can draw a chart at an exact size in pixels.
- Written on the plot if wanted: numbers of up- and down-regulated genes (volcano), coefficient, P-value and n (correlation), the test (bench data).
- Compounds: number of bars, and own colours for compounds you name (*+ Highlight*). X2K network: only the connecting proteins with the most links. UpSet plots: number of combinations.
- Keys: sizes in the bubble plot, evidence colours in STRING networks, names of the network modules.
- Networks: bold names, *Keep names apart*, larger names, and the same layout at every opening.
- Comparison table: a short version without the columns per run. Ways to add a list: *Short cards*.
- Themes of several runs have a colour scale (terms found by each run). The pairwise similarity heatmap lists the runs in the same order on both axes. UpSet plots show the full tool names. The bubble plot names its axis as Fisher's combined p-value, exploratory.
- Themes of several runs use the full width, with every run named; labels of the map of runs are no longer cut off; random lists without significant terms are visible in the robustness chart.
- GSEA plot: when the enrichment score is negative, the box with NES, adjusted P-value and leading edge sits inside the enrichment panel instead of over the row of gene positions.
- Compounds: every bar is named. The chart used a fixed height per bar, so with larger text the names of every second compound were dropped.

## Wording
- The robustness check speaks of subsamples, not bootstrap: genes are left out, not drawn again with replacement. The calculation is unchanged.
- Agreement between tools is described as descriptive, not as confirmation.
- Fisher's combined P-value is labelled exploratory: runs of the same list are not independent tests.
- *Top terms*: the bar axis says *Runs reporting the term* and the colour key *Rank within run*. A comparison is over runs, which are several tools only in the common case; the runs can equally be one tool on several gene lists.

## Known limitations
- Enrichr and Reactome cannot use a custom background.
- Lists that are pasted, or come from TCGA, have no known measured genes: upload them as a background.
- The robustness check tests MSigDB gene sets locally: it shares the background of the enrichment run, but not the tool's own gene sets or correction.
