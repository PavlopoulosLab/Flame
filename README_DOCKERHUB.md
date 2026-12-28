<!-- Badges -->

[![Docker Pulls](https://img.shields.io/docker/pulls/pavlopouloslab/flame.svg)](https://hub.docker.com/r/pavlopouloslab/flame)
[![License: GPL-3](https://img.shields.io/badge/License-GPL--3-blue.svg)](https://github.com/PavlopoulosLab/Flame/blob/main/LICENSE)

<p align="center"><img src="https://raw.githubusercontent.com/PavlopoulosLab/Flame/main/docs/flame-logo.png" alt="Flame logo" width="160"></p>

# Flame 3.0: The bioscientist’s everyday toolkit

Flame runs functional and literature enrichment on one or many gene lists with eight established tools
(g:Profiler, STRING, Enrichr, WebGestalt, PANTHER, GeneCodis, Reactome, clusterProfiler) plus your own GMT gene sets,
combines their results, and lets you explore them with interactive plots and networks. It also starts from
variants and GWAS results. It is free and open to everyone.

The workspace has four tabs: **Input** (every way to add a gene list), **Enrichment** (runs and comparisons),
**Regulators & drugs** (what controls a list, protein network) and **Gene tools** (inspect and transform a list).

This image bundles the web app and the versioned REST API behind a single port — no separate database or
reverse proxy needed to get started.

## Features

* **Inputs**: paste/upload IDs (19 formats) or ranked lists with scores; select genes on a volcano plot (preview of
  the table, draggable thresholds; save the up- and down-regulated genes as two linked lists and go straight to their
  GO enrichment), a 2D plot (UMAP/t-SNE/PCA) or an expression matrix (co-expression clusters, gene map, two-group test,
  correlation with a gene of interest by Pearson, Spearman and Kendall, boxplots of 2–3 sample groups with tests,
  pathway activity per sample, survival analysis with Kaplan–Meier curves and a univariate Cox model per gene with
  optional strata); map SNPs
  to genes; find genes, chemicals, diseases and seven other entity types in text or in **PDF documents** (EXTRACT;
  the PDFs stay in the browser, several open in tabs, and an annotated PDF can be downloaded); microRNAs → their
  experimentally supported targets (TarBase v9 + miRTarBase, via the miREvidence API) or miRDB predicted targets; **TCGA** tumours through cBioPortal (most mutated, amplified or deleted genes, genes co-expressed with a
  gene, genes that differ between two groups of tumours, genes higher or lower in tumours than in adjacent normal
  tissue for 16 cancer types, or your own MAF file); **nutrients and foods** (ChEMBL
  targets, UniProt proteins through ChEBI, GWAS Catalog diet and nutrient traits; CTD when it accepts automated
  queries); **Bench Data**: analysis of small lab experiments (qPCR Ct, ELISA, western blot band intensities, viability,
  reporter assays, flow cytometry percentages or any values per group, with an automatic test, Dunnett or Tukey post hoc tests, fold changes with confidence intervals and
  publication-style figures in colour or black and white, with axis breaks; *Swap the comparison* compares the rows within each group, e.g. NKT subsets within wild-type and knockout mice; normality tests laid out one column per group; all-pairs comparisons with a test-details table; choose which comparisons are drawn on the figure); UpSet set
  operations (intersection, union, XOR and more, with selectable bars); and **fetch gene lists** from a disease
  (choose among Open Targets, DisGeNET, OMIM, Orphanet, ClinVar, Jensen DISEASES and GWAS Catalog; merge several
  results), PubMed articles, GEO datasets (RummaGEO) or ClinVar (by gene, condition, rsID or accession); or start
  from variants or GWAS results and save the affected genes. Every selection is listed before it is saved, and
  saving returns to the Input tab.
* **Lists**: always in view; click a list to see its contents with gene annotations (symbol, Ensembl ID,
  description), edit it, or tick several lists to compare them (UpSet) or run the same enrichment on all of them.
* **Gene tools**: annotate a list (current symbol, name, gene type, chromosome location, Ensembl and Entrez IDs;
  Excel/TSV export), check and clean it (unrecognised IDs, outdated symbols, duplicates), filter it (by gene type or
  chromosome, drop placeholder names), convert IDs and find orthologs. Annotation uses MyGene.info.
* **Enrichment**: eight tools across 14,000+ organisms; over-representation (ORA) and, with clusterProfiler/fgsea,
  gene set enrichment (GSEA) of ranked lists on every MSigDB collection (H, C1–C9, grouped as on the MSigDB website)
  with the classic GSEA enrichment plot; literature enrichment (PubMed, GeneSigDB, Rummagene); cell types; your own
  pathway sets or a pasted signature (GMT, uploaded in the New run panel; ORA, or GSEA with a ranked list), custom
  backgrounds (upload one, up to 60,000 IDs, or choose one of your lists, for all tools or per tool; tools that cannot use
  a background are then left out), per-tool settings. Up to 20 runs per workspace can be queued or
  running at once.
* **Up- and down-regulated genes**: a dedicated step runs GO enrichment (and optionally KEGG, Reactome,
  WikiPathways) of both halves of a volcano selection with several tools at once; the results show them in one
  figure (up-regulated terms to the right, terms enriched in both on both sides, down-regulated terms to the left)
  or as two panels.
* **Beyond term lists**: transcription factors (ChEA3; RcisTarget motif enrichment for fly lists) and kinases (KEA3, or X2K upstream of the transcription factors), drug and CRISPR signatures that mimic or
  reverse a response (LINCS L1000), the STRING protein network with module detection and per-module enrichment,
  and robustness checks (subsampling stability, random-list control, FDR thresholds).
* **Redundancy reduction**: one representative term per group of similar terms, by shared genes (any source), by GO
  semantic similarity (Wang measure, as in GOSemSim) or through the REVIGO web service.
* **Results**: all annotation sources together or one tab per source (GO:BP, GO:CC, KEGG…); table, dot plot, lollipop plot, bar chart
  (coloured by source, significance or one colour), all ranked alike so every view shows the same top terms, scatter, heatmaps, networks, Sankey, chord, hive and Circos (edge
  bundling) views; GSEA enrichment plots; functional **themes** and word clouds; a **Parameters** box with the settings of the run (copy as text for a methods section); a selection panel with ranked, clickable genes, GeneCards and genome
  browser links, and KEGG maps with the user's genes coloured; undo/redo; chart text styling (font, titles, axis titles, tick labels, legend; *Aa Text*); image export of every
  figure (PNG, SVG, PDF, JPEG, WebP) and CSV/HTML exports.
* **Comparison**: compare tools, lists or strategies with Fisher's combined p-value, a **consensus rank** (Robust Rank
  Aggregation), a **Top terms** figure (terms most runs agree on, similar terms merged, optionally one panel per
  annotation source) and a rank chart, a table of which run found what, agreement statistics (Jaccard, rank correlation,
  McNemar / Cochran's Q, concordance at the top, MDS), UpSet, chord, Circos, bubble plot and heatmap.
* **Variants and GWAS** (an input option): rsIDs, VCF lines, HGVS or GWAS summary statistics annotated with Ensembl
  VEP (consequence, impact, gnomAD frequency, ClinVar) and trait associations; Manhattan and genome Circos plots;
  genes → a list → enrichment.
* **Networks**: STRING networks as multi-edge evidence networks; open networks, comparisons and variant reports in
  Arena3D (3D multilayer networks) or NORMA, or directly in STRING.
* **Display**: light/dark themes; every visualization has its own palette (Flame, colour-blind safe, vivid, pastel,
  grayscale, or your own colours), offered only where there is a chart or network; box and lasso selection on charts; progress bars on
  slow steps; works at phone width.
* **Workspaces**: private bookmarkable links, session save/load (lists, runs, analyses), automatic expiry.
* **Programmatic access**: versioned REST API (`/api/v1`) with an OpenAPI 3 document and Swagger UI, and a Python
  command-line client.

## Quick start

```bash
docker pull pavlopouloslab/flame:3.0
docker run -d --name flame -p 8000:8000 -v flame-data:/data pavlopouloslab/flame:3.0
```

Or with Compose:

```yaml
services:
  flame:
    image: pavlopouloslab/flame:3.0
    ports:
      - "8000:8000"
    volumes:
      - flame-data:/data
    restart: unless-stopped
volumes:
  flame-data:
```

Then open http://localhost:8000. The same server provides the web app and the versioned REST API (`/api/v1/...`;
interactive reference at `/__docs__/`, OpenAPI 3 specification at `/openapi.json`). Workspaces are stored in the
`flame-data` volume (`/data/flame.sqlite`), so they survive container upgrades. Pin a version tag (e.g. `3.0`,
rather than `latest`) for reproducible deployments.

This image is built for the main path (`FLAME_BASE_PATH=/`). For a subpath deployment, another R release, or any
other build-from-source option, see the [GitHub repository](https://github.com/PavlopoulosLab/Flame).

## Configuration (environment variables)

Set any of these with `-e VAR=value` on `docker run`, or under `environment:` in Compose.

| Variable | Default | Purpose |
|---|---|---|
| `FLAME_PORT`, `FLAME_HOST` | `8000`, `0.0.0.0` | Listening address inside the container |
| `FLAME_DB` | `/data/flame.sqlite` | Workspace database |
| `FLAME_WORKERS` | `4` | Background enrichment workers |
| `FLAME_MAX_ACTIVE_JOBS` | `20` | Enrichment runs and analyses a workspace may have queued or running at once; `FLAME_WORKERS` of them run at the same time, the rest wait their turn |
| `FLAME_RETENTION_DAYS` | `30` | Delete workspaces after this many days without use |
| `FLAME_MAX_LISTS` | `30` | Lists per workspace (0 = unlimited) |
| `FLAME_PUBLIC_URL` | – | Public base URL (used in links and emails) |
| `FLAME_SMTP_URL`, `FLAME_SMTP_FROM` | – | Optional "results ready" emails |
| `FLAME_WORKSPACE_LIMIT` | `200` | New workspaces per hour per client address (0 = no limit). It also caps notification email address changes per hour from one address (30 when it is not set) |
| `FLAME_MAX_VARIANT_ANALYSES` | `30` | Variant analyses kept per workspace |
| `FLAME_MAX_ANALYSES` | `50` | Background analyses (regulators, drugs, modules, robustness, metabolites) kept per workspace |
| `FLAME_TRUST_PROXY` | unset | Set to `1` behind a reverse proxy (nginx, Caddy). Otherwise all users share one rate limit and one limit on new workspaces. Then publish the port on 127.0.0.1 only. |
| `FLAME_RATE_LIMIT` | `600` | API requests per minute per client address (0 = no limit, e.g. for local testing) |
| `FLAME_NCBI_API_KEY` | – | NCBI E-utilities key for the PubMed and ClinVar inputs (10 instead of 3 requests per second; recommended for public servers) |
| `FLAME_MIREVIDENCE_TOKEN` | – | Token for the miREvidence API: experimentally supported microRNA targets (TarBase v9 + miRTarBase) in *From microRNAs*. Without it, the predicted miRDB targets are used |
| `FLAME_MAX_MIRNAS` | `2000` | microRNAs per search in *From microRNAs* |

## Deployment

Run the container behind an HTTPS reverse proxy (nginx, Apache, Caddy, …) on port 443 and forward to `FLAME_PORT`
(`8000` by default). The server sets security headers and a strict Content-Security-Policy; the web app loads no
third-party scripts, fonts or cookies. The only exception is the promotional video on the Home page, which loads YouTube's
privacy-enhanced player (`youtube-nocookie.com`, allowed by `frame-src`) only after the visitor presses play.

## Learn more

Source code, the full configuration reference, building from source, and tests: the
[GitHub repository](https://github.com/PavlopoulosLab/Flame).

## Publications

If you use Flame, please cite:

* Karatzas E., Baltoumas F.A., Aplakidou E., Kontou P.I., Stathopoulos P., Stefanis L., Bagos P.G., Pavlopoulos G.A. (2023)
  **Flame (v2.0): advanced integration and interpretation of functional enrichment results from multiple sources.**
  *Bioinformatics* 39(8):btad490. doi: [10.1093/bioinformatics/btad490](https://doi.org/10.1093/bioinformatics/btad490)
* Thanati F., Karatzas E., Baltoumas F.A., Stravopodis D.J., Eliopoulos A.G., Pavlopoulos G.A. (2021)
  **FLAME: a web tool for functional and literature enrichment analysis of multiple gene lists.**
  *Biology* 10(7):665. doi: [10.3390/biology10070665](https://doi.org/10.3390/biology10070665)

## License

This project is licensed under the **GNU General Public License v3.0 (GPL-3)** – see the
[LICENSE](https://github.com/PavlopoulosLab/Flame/blob/main/LICENSE) file for details.
