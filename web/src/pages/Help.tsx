import type { ReactNode } from 'react'
import { Link, NavLink, useParams } from 'react-router-dom'
import { API_BASE } from '../api/client'
import { useConfig } from '../api/hooks'
import { CopyButton } from '../components/ui'

interface Topic { id: string; title: string; body: ReactNode }

// The server's retention (FLAME_RETENTION_DAYS), as on the Home and Privacy pages.
function RetentionDays() {
  const { data: config } = useConfig()
  return <>{config?.limits.retentionDays ?? 30}</>
}

const Example = ({ kind, children }: { kind: string; children: ReactNode }) => (
  <Link className="btn btn-secondary btn-sm" to={`/start?new=1&example=${kind}`}>{children}</Link>
)


/** A file sample with real tab characters: tabs are highlighted on screen and copied as tabs. */
function Sample({ text }: { text: string }) {
  const lines = text.split('\n')
  return (
    <div className="format-sample-wrap">
      <pre className="format-sample" aria-label="Example file content (columns separated by tabs)">
        {lines.map((l, i) => (
          <span key={i}>{l.split('\t').map((cell, j) => (
            <span key={j}>{j > 0 && <span className="tab-char">{'\t'}</span>}{cell}</span>
          ))}{i < lines.length - 1 ? '\n' : ''}</span>
        ))}
      </pre>
      <CopyButton text={text} label="Copy sample" />
    </div>
  )
}

interface Format { id: string; title: string; ext: string; use: string; columns: ReactNode; sample: string; file: string; example?: string; notes?: ReactNode }
const FORMATS: Format[] = [
  { id: 'list', title: 'Gene or protein list', ext: '.txt', use: 'Paste or upload IDs', file: '/inputs/examples/upload/file', example: 'upload',
    columns: <>One identifier per line (commas, semicolons and tabs also work). Gene symbols, Ensembl, Entrez, UniProt and 15 more ID types; choose the type when uploading.</>,
    sample: 'CACNB2\nALOX15B\nDUSP1\nSTEAP2\nMAOA',
    notes: <>Example: 200 genes drawn at random, on every load, from the 250 most significantly up-regulated (at least 4-fold) in liver tumours vs normal liver (TCGA LIHC, the volcano example's table; Cancer Genome Atlas Research Network 2017, <em>Cell</em>). They are mostly cell-division genes, so KEGG finds Cell cycle, p53 signalling and related pathways. The ranked example (GSEA) is the airway dexamethasone experiment (Himes et al. 2014, <em>PLoS One</em>; GEO GSE52778).</> },
  { id: 'ranked', title: 'Ranked list (for GSEA)', ext: '.tsv', use: 'Paste or upload IDs → “IDs with scores”', file: '/inputs/examples/ranked/file', example: 'gsea',
    columns: <>Two tab-separated columns: <code>gene</code> and <code>score</code> (any number: log2 fold change, signed −log10 p, t-statistic). Include all measured genes. A header row is allowed (tick “skip first row”).</>,
    sample: 'gene\tscore\nCACNB2\t9.5884\nALOX15B\t9.2522\nDUSP1\t9.004\nDNM1\t-8.6878',
    notes: <>Example: all ~12,400 expressed genes of the airway dexamethasone experiment (Himes et al. 2014), scored by sign(log2FC) × −log10 p from limma-voom paired by donor.</> },
  { id: 'volcano', title: 'Differential-expression table (volcano plot)', ext: '.tsv / .csv', use: 'From a volcano plot', file: '/inputs/examples/volcano/file', example: 'volcano',
    columns: <>A header row and at least three columns: gene ID, log2 fold change and p-value (raw or adjusted). Other columns are ignored. Flame guesses which column is which; you can change it.</>,
    sample: 'gene\tlog2FC\tpadj\nCLEC1B\t-7.638\t8.28e-143\nBMP10\t-7.929\t6.89e-138\nSTAB2\t-6.105\t9.42e-134',
    notes: <>Example: liver hepatocellular carcinoma vs adjacent normal liver (TCGA LIHC: 371 tumours, 50 normals; edgeR TMM + limma-voom, Benjamini–Hochberg). Its up- and down-regulated genes point to different biology (cell division up; immune and liver functions down), so it suits the up &amp; down GO analysis. A second example in the dialog: dexamethasone vs untreated airway smooth-muscle cells, 4 donors (Himes et al. 2014, <em>PLoS One</em> 9:e99625; Bioconductor <code>airway</code>), limma-voom paired by donor.</> },
  { id: 'reduction', title: '2D coordinates (UMAP, t-SNE, PCA)', ext: '.tsv / .csv', use: 'From a 2D plot', file: '/inputs/examples/reduction/file', example: 'reduction',
    columns: <>A header row; a gene column and two coordinate columns. Optional: a column to colour by (e.g. cluster) and a numeric column to size by.</>,
    sample: 'gene\tUMAP1\tUMAP2\tcell_type\tmean_expression\nIL7R\t-2.167\t-4.609\tMemory CD4 T cells\t0.869\nLYZ\t2.143\t2.092\tCD14 monocytes\t1.846\nMS4A1\t-3.335\t-0.197\tB cells\t0.353',
    notes: <>Example: a real UMAP of 2,500 genes from 2,638 blood cells (10x Genomics PBMC 3k; Zheng et al. 2017, <em>Nat Commun</em>; CC BY 4.0). Genes expressed in the same cells sit together; colour = the cell type where a gene is specific.</> },
  { id: 'expression', title: 'Expression matrix', ext: '.tsv / .csv', use: 'From expression data', file: '/inputs/examples/expression/file', example: 'expression',
    columns: <>A header row; first column = gene ID, then one numeric column per sample (counts, TPM, intensities or log values). Counts and intensities are log2(x + 1) transformed automatically. Up to 30,000 genes and 20 MB.</>,
    sample: 'gene\tuntreated_N052611\tuntreated_N061011\tdexamethasone_N052611\tdexamethasone_N061011\nZBTB16\t5\t12\t429\t1113\nKLF15\t52\t34\t702\t1355\nDUSP1\t1213\t695\t4541\t6840',
    notes: <>Example (the sample shows 4 of the 8 columns): raw counts of the 4,000 most variable genes in 8 airway samples (4 donors, untreated vs dexamethasone; Himes et al. 2014). One donor is female, so Y-chromosome genes form their own cluster — a real donor effect.</> },
  { id: 'survival', title: 'Clinical table (survival)', ext: '.tsv / .csv', use: 'From expression data → Survival', file: '/inputs/examples/survival_clinical/file', example: 'survival',
    columns: <>A header row; first column = sample name (as in the expression table), then a follow-up time column and an event column (1/0, TRUE/FALSE, dead/alive, 1:DECEASED…). Optional: other columns, e.g. stage, to stratify by.</>,
    sample: 'sample\tOS_MONTHS\tOS_STATUS\tSTAGE\nTCGA-2Y-A9GS-01\t23.8\t1:DECEASED\tIV\nTCGA-2Y-A9GT-01\t53.4\t1:DECEASED\tI\nTCGA-2Y-A9GU-01\t63.7\t0:LIVING\tI',
    notes: <>Example: overall and progression-free survival and stage of 365 liver tumours (TCGA LIHC, PanCancer Atlas, via cBioPortal); its expression table holds the genes of ten Hallmark sets (<a href={`${API_BASE}/inputs/examples/survival/file`} download>download</a>).</> },
  { id: 'mirna', title: 'microRNA list', ext: '.txt', use: 'From microRNAs', file: '/inputs/examples/mirna/file', example: 'mirna',
    columns: <>One microRNA per line in miRBase form (<code>hsa-miR-21-5p</code>, <code>hsa-let-7a-5p</code>). A name without <code>-5p</code>/<code>-3p</code> uses both arms. Up to 2,000 microRNAs. Flame finds their experimentally supported targets (TarBase v9 and miRTarBase, via miREvidence) or their predicted targets (miRDB v6, score &gt; 80), and lets you keep genes hit by several of your microRNAs.</>,
    sample: 'hsa-miR-21-5p\nhsa-miR-17-5p\nhsa-miR-191-5p\nhsa-miR-155-5p',
    notes: <>Example: the 21 microRNAs up-regulated in at least 3 of 6 solid cancers (Volinia et al. 2006, <em>PNAS</em> 103:2257, Table 2), with 2006 names mapped to current miRBase names.</> },
  { id: 'snps', title: 'SNP list', ext: '.txt', use: 'From SNPs', file: '/inputs/examples/snps/file', example: 'snps',
    columns: <>One dbSNP rsID per line (human).</>, sample: 'rs429358\nrs7412\nrs1801133\nrs6025' },
  { id: 'variants', title: 'Variants', ext: '.txt / .vcf', use: 'Input → From variants or GWAS', file: '/variants/examples/variants/file', example: 'variants',
    columns: <>One variant per line, in any of these forms: rsID; VCF columns <code>CHROM POS ID REF ALT</code> (tab- or space-separated; header lines starting with <code>##</code> are skipped); <code>chr:pos:ref:alt</code>; or HGVS (<code>ENST…:c.803C&gt;T</code>). Positions are GRCh38.</>,
    sample: 'rs429358\nrs7412\n7\t140753336\t.\tA\tT\n17:7674220:C:T\nENST00000366667:c.803C>T' },
  { id: 'gwas', title: 'GWAS summary statistics', ext: '.tsv / .csv', use: 'Input → From variants or GWAS', file: '/variants/examples/gwas/file', example: 'gwas',
    columns: <>A header row with a variant column (<code>SNP</code>, <code>rsid</code>…) and a p-value column (<code>P</code>, <code>pval</code>…); optionally <code>CHR</code> and <code>BP</code> (GRCh38). Up to 2,000 of the most significant rows are analysed.</>,
    sample: 'SNP\tCHR\tBP\tP\nrs6733839\t2\t127135234\t6e-118\nrs3851179\t11\t86157598\t3e-48\nrs679515\t1\t207577223\t7e-46',
    notes: <>Example: 89 lead associations for Alzheimer’s disease from Bellenguez et al. 2022, <em>Nat Genet</em> 54:412 (GWAS Catalog GCST90027158).</> },
  { id: 'gmt', title: 'Custom gene sets (GMT)', ext: '.gmt', use: 'New run → Your own pathway sets → + Upload GMT', file: '/inputs/examples/gmt/file', example: 'gmt',
    columns: <>One gene set per line, tab-separated: set ID, description, then the genes (as many columns as needed). No header row.</>,
    sample: 'HALLMARK_APOPTOSIS\tapoptosis\tCASP3\tCASP8\tBAX\tBCL2L11\tFAS\nHALLMARK_HYPOXIA\thypoxia\tVEGFA\tSLC2A1\tPGK1\tLDHA\tADM\nHALLMARK_GLYCOLYSIS\tglycolysis\tHK2\tPFKP\tALDOA\tENO1\tPKM\tLDHA\nHALLMARK_P53_PATHWAY\tp53 pathway\tCDKN1A\tMDM2\tBAX\tGADD45A\tSESN1\nHALLMARK_TNFA_SIGNALING_VIA_NFKB\tTNF-alpha signaling via NF-kB\tNFKBIA\tTNFAIP3\tJUN\tFOS\tIL6',
    notes: <>The example file is the MSigDB Hallmark collection (human gene symbols).</> },
  { id: 'text', title: 'Free text', ext: '.txt', use: 'From text', file: '/inputs/examples/textmining/file', example: 'textmining',
    columns: <>Any plain text, such as an abstract. Gene and protein names are found with the EXTRACT tagger.</>,
    sample: 'The combined treatment of aspirin and cisplatin suppressed the expression of the anti-apoptotic protein Bcl-2…' },
]

function FormatsTopic() {
  return (
    <>
      <p>Every file format Flame reads, with a sample and a downloadable example file you can open, edit and upload. In the samples, <span className="tab-char tab-legend">{'\t'}</span> marks a <strong>tab character</strong>: copying a sample keeps the tabs, so it pastes correctly into Flame or a spreadsheet. Comma-separated (.csv) files work wherever tab-separated files do.</p>
      <nav className="format-index" aria-label="Formats">{FORMATS.map((f) => <a key={f.id} href={`#fmt-${f.id}`}>{f.title}</a>)}</nav>
      {FORMATS.map((f) => (
        <section key={f.id} id={`fmt-${f.id}`} className="format-card">
          <div className="row between wrap">
            <h3>{f.title} <span className="muted small">{f.ext}</span></h3>
            <span className="row wrap">
              <a className="btn btn-secondary btn-sm" href={`${API_BASE}${f.file}`} download>Download example file</a>
              {f.example && <Link className="btn btn-ghost btn-sm" to={`/start?new=1&example=${f.example}`}>Open this example</Link>}
            </span>
          </div>
          <p className="small"><strong>Use with:</strong> {f.use}</p>
          <p className="small">{f.columns}</p>
          <Sample text={f.sample} />
          {f.notes && <p className="muted small">{f.notes}</p>}
        </section>
      ))}
      <section className="format-card">
        <h3>Session file <span className="muted small">.json / .json.gz</span></h3>
        <p className="small">Written by <em>Session → Save</em> and read by <em>Session → Load</em>: a JSON document (optionally gzip-compressed) with your lists, gene sets, finished results, variant analyses and display settings. It holds plain data only. See <Link to="/help/session">Sessions</Link>.</p>
      </section>
    </>
  )
}

const TOPICS: Topic[] = [
  {
    id: 'start',
    title: 'Getting started (tutorial)',
    body: (
      <>
        <p>Flame takes one or more lists of genes or proteins and tells you which biological functions, pathways, diseases and other annotations are over-represented in them. A full analysis takes three steps.</p>
        <ol className="tutorial">
          <li>
            <h3>Open a workspace</h3>
            <p>Press <strong>Start an analysis</strong> on the Home tab. Flame creates a private workspace with its own link — bookmark it to come back later.</p>
          </li>
          <li>
            <h3>Add a list</h3>
            <p>Open the <strong>Input</strong> tab (or press <strong>+ Add list</strong>) and choose how to provide genes: paste IDs, upload a file, select genes on a volcano or 2D plot, test and plot a small lab experiment (<em>Bench Data</em>), map SNPs, find genes in text, or combine existing lists — or fetch genes from a disease, PubMed articles, a GEO dataset, TCGA or ClinVar. Every method has a <em>Load example</em> button. <strong>Save list</strong> stores the list and brings you back to the Input tab, so you can add another; the saved list appears under <em>Lists</em> on the left.</p>
          </li>
          <li>
            <h3>Run enrichment</h3>
            <p>Press <strong>+ New run</strong> on the Enrichment tab, tick the list (or several lists) to analyse, pick one or more tools and the annotation sources to search (GO and KEGG are selected by default), then <strong>Run enrichment</strong>. Each tool and list becomes a card that shows progress and the number of significant terms. To analyse several lists at once, tick them under <em>Lists</em> and press <strong>Run enrichment on selected</strong>.</p>
          </li>
          <li>
            <h3>Explore</h3>
            <p>Open a finished card to see the results as a dot plot, bar chart, table, heatmaps and networks. The tabs at the top show all annotation sources together or one at a time (GO:BP, GO:CC, KEGG…). Filter and search on the left; click terms to collect them on the right and export them.</p>
          </li>
          <li>
            <h3>Compare</h3>
            <p>Tick two or more finished cards and press <strong>Compare</strong> to see which terms the tools (or lists) agree on, with a combined p-value.</p>
          </li>
        </ol>
        <p><Example kind="demo">Open the worked example</Example> — it loads a 200-gene list and runs g:Profiler and STRING so you can explore real output immediately.</p>
        <p>Every option has a ready-made example: use the <strong>Examples</strong> menu in the workspace (or the cards on the Home tab) to load data for GSEA, comparing tools or strategies, custom gene sets, protein networks, expression matrices, microRNAs, variants and GWAS. Example and format files are listed under <Link to="/help/formats">Input files and formats</Link>.</p>
        <p>Working with SNPs or GWAS results rather than gene lists? Start from <Link to="/help/variants">Variants and GWAS</Link>. Have a ranked list (all genes with a score)? See <Link to="/help/gsea">Ranked lists (GSEA)</Link>.</p>
      </>
    ),
  },
  {
    id: 'inputs',
    title: 'Adding lists',
    body: (
      <>
        <h3>The Input tab and your lists</h3>
        <p>The workspace has four tabs: <strong>Input</strong>, <strong>Enrichment</strong>, <strong>Regulators &amp; drugs</strong> and <strong>Gene tools</strong>. Variant and GWAS analysis is one of the input options (<em>From variants or GWAS</em>), since its result is a gene list; your variant analyses are listed under the input options. A new workspace opens on <strong>Input</strong>, which shows every way to add a list as a card and, below them, the robustness check (<em>Check a list</em>); <strong>+ Add list</strong> takes you there from anywhere. After <strong>Save list</strong> you are back on the Input tab, with a line confirming what was saved and a <em>Run enrichment</em> shortcut.</p>
        <p>Your lists are always in view: in the workspace they sit in the panel on the left, and the results, comparison and variants pages show them in a <em>Your lists</em> box. In the workspace panel you can:</p>
        <ul>
          <li><strong>See a list's contents</strong> — click its name (or <em>⋯ → View contents</em>). The IDs are shown with their annotations where available: gene symbol, Ensembl gene ID and description, fetched from g:Profiler (g:Convert). The search box matches IDs, names and descriptions.</li>
          <li><strong>Edit a list</strong> — <em>⋯ → Edit contents</em>: one ID per line (or <code>ID score</code> pairs for a ranked list). Duplicates and invalid IDs are dropped on save, and <em>Undo</em> restores the previous contents. Runs already made from the list keep their results; start a new run to analyse the edited list.</li>
          <li><strong>Tick lists</strong> and then <strong>Run enrichment on selected</strong> (the same analysis on every ticked list) or <strong>Compare selected</strong> (an UpSet plot of two to six lists, see <em>Combining lists</em> below).</li>
          <li>Rename, download (Excel, CSV), convert IDs, find orthologs, build a protein network or delete a list from its <em>⋯</em> menu.</li>
        </ul>
        <p>Steps that take a while — fetching from public databases, mapping, saving — show a progress bar with the elapsed time. These are single requests, so the bar shows that work is in progress, not a percentage; enrichment runs and variant analyses report real progress.</p>
        <h3>Paste or upload IDs</h3>
        <p>One identifier per line, or separated by commas, tabs or semicolons. Duplicates are removed (case-insensitive) and entries with unusual characters are skipped and reported. Choose the organism and the ID type; "Gene symbol" works for most tools. A list holds up to 20,000 IDs (60,000 with scores), and a workspace up to 30 lists. <Example kind="upload">Example</Example></p>
        <h3>IDs with scores (ranked list)</h3>
        <p>For gene set enrichment analysis, choose <em>IDs with scores (ranked list, for GSEA)</em> in the upload dialog and give two columns: the ID and a score (e.g. log2 fold change, signed −log10 p, or a t-statistic). Include all measured genes, not only the significant ones. A header row can be skipped. Ranked lists are marked <em>ranked</em> in the list rail; they can also be used for ordinary (ORA) runs, which ignore the scores.</p>
        <h3>From a volcano plot</h3>
        <p>Upload differential-expression results (CSV/TSV) with a gene column, a log2 fold-change column and a p-value column. Flame shows the first rows of the table, with the columns it will use highlighted, and guesses which column is which; check them, set the cut-offs, then select genes by dragging a box or lasso, or with the <em>Up</em>, <em>Down</em> and <em>All significant</em> buttons. Red dotted lines show the cut-offs. Genes exactly on a cut-off are included (p ≤, |log2FC| ≥); choose <em>Leave out</em> to use &lt; and &gt;. The y axis is −log10 p; tick <em>p-value axis on the right</em> to add a second axis labelled with the p-values themselves (1, 0.05, 1e-23…; the legend then moves under the plot). The <strong>Selected genes</strong> table under the plot lists what you picked, most significant first, with log2 fold change, p-value and direction; remove single genes with ×, copy them, then <em>Save list</em>. <strong>Highlight genes in the figure:</strong> type gene names (any case; <code>HOX*</code> matches every HOX gene) or select genes with the box or lasso and press <em>Add selected</em>; their names are written next to the points. To colour sets of genes differently, press <em>+ New group</em> and pick the group to add to. Each group has its own fill and outline colour, shape, size, opacity and gene-name labels (colour, size, bold, and a <em>halo</em>, on by default: a white outline around the letters, so names stay readable over points and lines; its colour and width can be changed, or it can be turned off), set under <em>Style…</em>; <em>Label halos</em> turns the halo on or off for every group; <em>Recolour groups</em> applies a set of colours at once (also a colour-blind safe one), <em>Other genes</em> fades the rest of the plot, and labels can be dragged on the plot. The groups appear in the legend and in the downloaded image, even when selection highlighting is left out, and are kept while the browser tab is open. <em>Save whole table as ranked list</em> keeps every gene with the score sign(log2FC) × −log10 p, ready for GSEA. <strong>Up and down separately:</strong> <em>Save and continue to GO enrichment</em> stores the up- and down-regulated genes at the current cut-offs as two linked lists (and, if ticked, the whole table as a ranked list), then opens the <em>GO enrichment of up- and down-regulated genes</em> step: pick one or more tools and the GO aspects (optionally KEGG, Reactome, WikiPathways), and Flame runs each tool on both lists. When a tool's two runs finish, <em>Open up &amp; down figure</em> shows the dot plot or bar chart with terms of the up-regulated genes at the top (values to the right), terms enriched in both lists in the middle (on both sides) and terms of the down-regulated genes at the bottom (values always to the left). <em>Two panels</em> draws the two lists as separate figures. Two examples: <em>liver tumour vs normal</em> (TCGA; up- and down-regulated genes with distinct functions, good for the up &amp; down analysis) and <em>dexamethasone (airway)</em>. <Example kind="volcano">Example</Example></p>
        <h3>Bench Data</h3>
        <p>a quick check of a small lab experiment (qPCR, ELISA, western blot, viability, reporter assay, flow cytometry), not a replacement for dedicated statistics or analysis software. Three steps: <em>1. Table</em>: paste or upload a <em>grouped table</em> (genes or targets in rows, one column per sample) or a <em>column table</em> (one column per group, one row per replicate). Flame reads the layout from the table. If it reads it wrong, e.g. with gene IDs in the first column, switch <em>Table layout</em> to the right one. With genes or readouts in rows and the samples grouped, <em>Swap the comparison</em> compares the rows with each other within each group instead of the groups within each row: e.g. NKT1, NKT2 and NKT17 cells within wild-type and within knockout mice, instead of knockout vs wild type for each subset (the <em>NKT populations</em> example). Each mouse keeps its values, so a repeated-measures test pairs its subsets. It needs values that are ready (no reference gene or normalising row). <em>2. Group the samples</em>: Flame reads the sample names from the column headers and pre-fills the groups when the names allow it (<code>Control 1</code>, <code>Control 2</code> → Control; <code>WT_a</code>, <code>WT_b</code> → WT); set the number of groups (up to 24), name and colour each one, tick samples and send them to a group, as in the expression boxplots. Samples in no group are left out. The control is the group named like one (control, vehicle, untreated, mock, WT, DMSO, PBS…), else the first; it can be changed. <em>3. Tests and figure</em>. Three options. <em>Which test? (normality)</em>, the first: normality tests for each group (D'Agostino–Pearson and Anderson–Darling from n = 8, Shapiro–Wilk, Kolmogorov–Smirnov with the Lilliefors p-value), the probability of a lognormal rather than Gaussian distribution, an equal-SD check and QQ plots, then a suggested test. The tests are laid out with one column per group, and for each test its statistic (A2*, K2, W, KS distance), P value, whether it passed (alpha = 0.05) and the P value summary; a group whose values are all the same (e.g. a control set to 100) shows <em>Invalid input data</em> for the tests that need some spread, and its equal-SD check (Bartlett's test) is left out. A test that pools the SDs would then give p-values that are too small, so Welch's t test is suggested for two groups (with one SD at 0 it is a one-sample t test against that value) and Brown–Forsythe ANOVA for more. Otherwise the suggested test is one of: unpaired or Welch's t test, ordinary or Welch ANOVA, paired / repeated-measures versions for matched samples, a log scale for lognormal data, or Mann–Whitney / Kruskal–Wallis / Wilcoxon / Friedman. It runs with one click. Then the two analyses: <em>Bench Data (values ready)</em> for values that are ready, e.g. processed in Excel (fold changes including qPCR 2^−ΔΔCt, band intensities, % viability, pg/mL, reporter ratios, % of cells), optionally <em>normalised to a row</em> such as a loading control or a Renilla control (then tested on log2 ratios), and with <em>ratios or fold changes</em> tested on a log2 scale; or <em>qPCR ΔΔCt</em> from raw Ct values and one or more reference genes (→ ΔCt, fold change 2^−ΔΔCt; tested on ΔCt). The tests (<em>Auto</em>: Welch's t test for two groups, ordinary one-way ANOVA with Dunnett's test against the control for more). Two groups: unpaired t test, Welch's t test, paired t test, ratio paired t test, Mann–Whitney, Kolmogorov–Smirnov, Wilcoxon matched pairs. Three or more groups: ordinary, Welch or Brown–Forsythe one-way ANOVA, repeated-measures ANOVA (Geisser–Greenhouse corrected), Kruskal–Wallis, Friedman; then Dunnett, Tukey, Šídák, Bonferroni, Holm–Šídák or Fisher's LSD (Games–Howell or Dunnett's T3 after Welch / Brown–Forsythe, Dunn's after the non-parametric tests), each group vs the control or all pairs (<em>Compare</em>: with <em>All pairs of groups</em> a control-only test such as Dunnett's switches to Tukey's, the ANOVA itself does not change). After the comparisons, <em>Test details</em> lists the two group means, the difference, its SE, n1, n2, the statistic (q for Tukey and Games–Howell, t for the others), the degrees of freedom, the p adjusted for the multiple comparisons and its summary. With several rows, the p corrected across rows has its own column. Two-way ANOVA (rows × groups) with comparisons within each row; one-sample t or Wilcoxon tests of each group vs a value (by default 1 for fold changes, or the control's value when all its replicates share it, e.g. 100 for % of control); a group whose values are all the same (e.g. a control set to 100) cannot be tested and is listed with the reason, the others are still tested. With several rows (except in two-way ANOVA, where nothing is corrected), the p-values are also corrected across rows: <em>Correct across rows</em> chooses Holm (the default), Benjamini–Hochberg FDR or none. Each comparison (or one-sample test of a group) is corrected over the rows that make the same comparison, and the main test of each row over all rows. The stars, the brackets (also with exact p) and the saved gene lists then use the corrected p-value. The tables and exports show the raw p and the corrected one side by side. Normality (Shapiro–Wilk) and equal-SD checks (F test or Brown–Forsythe) are reported. With several genes or readouts, <em>Show</em> picks one at a time (its own figure, sized to its groups, with its comparisons, statistics and exports; <em>All</em>, the last button, shows them together). The figure. Its options are in three groups: <em>Chart</em> (chart type, colour or black &amp; white, the colour palette, error bars, p-values), <em>Titles</em> and <em>Text and legend</em>; the bar <em>More chart options</em> opens points and shapes, bar width and error-bar caps, the y axis (range, log scale, break) and the figure size. It has a plot title and axis titles you can write, each with its own size, bold and italic (shared with every chart in Flame, as with <em>Aa Text</em>), tick labels with their own size, bold and italic (the x labels horizontal, slanted or vertical), a legend placed below, above, to the right or inside the plot (or hidden) with its own size, bold and italic, and a font for all the text (Arial, Helvetica, Calibri, Verdana, Times New Roman, Georgia, Courier New): bars, scatter dot plot, box or violin plot (mean ± SD, SEM or 95% CI), or stacked bars (e.g. cell-cycle phases); points with a chosen shape (or one per group), size, spread, hollow or filled; bar/box width and error-bar caps; p-value brackets with stars or exact p (or hidden); <em>Comparisons shown on the plot</em>, above the figure, chooses which comparisons are drawn (all, only the significant ones, none, or each one by tick box: e.g. leave out TGF-b vs TGF-b DP) while the tables and exports keep every comparison. <em>Only significant</em> and <em>Hide ns</em> hide each ns comparison in its own gene or readout; axis range, log scale, text size, an optional <em>axis break</em>; colour or <em>black &amp; white</em>; and the figure size, which the exported SVG, PDF or PNG keeps. With an automatic width, neighbouring groups keep a fixed minimum distance apart: in a narrow window the figure scrolls sideways instead of squeezing the points, mean lines and brackets into each other. A <em>Figure width</em> you type is kept, with a note if groups may overlap at that width (the mean lines of a scatter dot plot are as wide as a bar, and brackets clear the top of a violin). Example experiments show the layouts: qPCR of glucocorticoid target genes (as fold changes from Excel, or as raw Ct values for ΔΔCt), a western blot of AKT phosphorylation, flow cytometry of a G2/M arrest, an MTT cisplatin dose response, an ELISA of LPS-induced cytokines, an NF-κB luciferase reporter, and NKT1, NKT2 and NKT17 cells in wild-type and knockout mice (<em>Flow cytometry: NKT populations in WT and KO mice</em>), which shows <em>Swap the comparison</em>. The results are shown as tables (comparisons with fold changes or differences, 95% CIs, p-values and the test statistic; descriptive statistics: n, mean, SD, SEM, 95% CI of the mean, median and range. On a log2 scale they show the geometric mean with its 95% CI, and the SD and SEM of the log2 values.) and export as Excel, CSV, TSV, plain text, Markdown, HTML or PDF (both with the figure) or JSON, all tables or one at a time; a table can also be copied to paste into Excel or another program (in <em>Which test?</em>, <em>All tables</em> copies every normality table, each under its title), and the methods sentence copied. The genes that changed in a chosen comparison (all, up or down) can be saved as a list. Technical replicates should be averaged first: one value per sample. <Example kind="bench">qPCR example</Example></p>
        <h3>From a 2D plot (UMAP, t-SNE, PCA)</h3>
        <p>Upload a table with a gene column and two coordinate columns; optionally a column to colour by (e.g. cluster) and one to size by. Lasso the points you want; they appear in the <strong>Selected genes</strong> table under the plot (with their colour value, e.g. the cluster), where you can remove single genes before saving. <Example kind="reduction">Example</Example></p>
        <h3>From SNPs</h3>
        <p>Paste dbSNP rsIDs (human only). Flame maps them to genes with g:SNPense and shows the variant effects; save the genes as symbols or Ensembl IDs. <Example kind="snps">Example</Example> For a full variant report (consequences, impact, ClinVar, traits, VCF and GWAS input) use <Link to="/help/variants">Variants and GWAS</Link>.</p>
        <h3>From text</h3>
        <p>Paste an abstract or any text, or drop a CSV file (Excel workbooks are not read: save the sheet as CSV first; up to 10 MB). At most 500,000 characters are used; a longer file is cut and the dialog says so. The EXTRACT tagger finds gene and protein names for the chosen organism. Ambiguous names are not selected by default — tick them if they are right. <Example kind="textmining">Example</Example></p>
        <p><strong>PDF document</strong> (in the same dialog) annotates whole PDFs, as OnTheFly 2.0 did — choose several at once (up to 10), or press <em>Load example PDFs</em> to open two papers (Xiahou et al. 2017, Nat Commun, on NMI and IFP35; Milligan 2013, Mol Pharmacol, on GPCR oligomerization). Each PDF opens in its own tab with its own options: the organism (for gene names) and the entity types to look for (with <em>Select all</em> and <em>Select none</em>); new PDFs start with the options last used, and <em>Annotate again</em> applies changed options to that PDF. Each tab has two views. <em>Viewer</em> keeps the file's exact look: the pages are drawn as in the file (PDF.js) and every name the EXTRACT tagger recognises is highlighted on top, coloured by type: genes and proteins of the chosen organism, chemicals, diseases, tissues, organisms, GO processes, components and functions, phenotypes and environments; tick which types to show. <em>Entities</em> lists them in one sortable table per type (name, ID, mentions, pages), with a filter that says how many of them match. Click a highlight, or a name in the tables, for a short summary of what it is: genes from NCBI Gene (via MyGene.info), chemicals from PubChem (ChEBI's description first), organisms from the ENA taxonomy (rank and lineage), and GO, disease, tissue, environment and phenotype terms from their ontology in EBI OLS; an ambiguous name shows its entries (summaries of the first three in the viewer, all of them in the tables). <em>Download annotated PDF</em> gives the original file with standard highlight annotations added; each one's note names the entity, its type, ID and link, and the page content is not changed, so it opens in any PDF reader. The entities export as <em>Excel</em> (all entities, then one sheet per type) or <em>CSV</em>, and the genes can be saved as a list. The PDF stays in your browser; only its text is sent to the tagger, and only the ID of an entity you click is sent for its summary. Up to 150 pages and 50 MB per file; scanned PDFs without a text layer cannot be annotated yet. For more advanced document annotation and co-occurrence analysis, use <a href="https://onthefly.pavlopouloslab.info" target="_blank" rel="noopener noreferrer">OnTheFly 2.0</a>.</p>
        <p><strong>CSV table</strong> (in the same dialog) annotates tables the same way: choose CSV files (comma, semicolon or tab separated; up to 10, 10 MB each; a larger file is refused before it is read, and Excel workbooks are not read, so save the sheet as CSV first), or press <em>Load example CSV files</em> for two files made for Flame (cancer drugs and their targets, and TP53 interactors). Each file opens in its own tab with its own <em>Annotation settings</em> (the organism and the entity types the tagger looks for; <em>Annotate again</em> applies changes). The <em>Viewer</em> shows the file as a table, with column letters and row numbers as in a spreadsheet, and every recognised name highlighted in its cell; the coloured chips above it only show or hide the highlights of a type. <em>Entities</em> lists the names per type with the rows they are in. <em>Download annotated CSV</em> gives the table with one more column naming the entities found in each row. The cells' text is sent to the tagger one row per line (with " | " between cells, so names in neighbouring cells are not joined); the file itself stays in your browser. A file saved as UTF-8 is read as is. Any other file is read as Windows-1252 (what Excel on Windows writes for "CSV (Comma delimited)"), and a note says so. Annotating one file (PDF or CSV) may take at most 2 minutes. Then Flame stops waiting for the tagger, keeps the entities found so far and says which parts are missing. <em>Stop</em> stops waiting sooner. Only that file stops, so the rest of Flame keeps working. A request already sent to the tagger is not cancelled on the server; it ends there within the same 2 minutes. A part the tagger fails on is tried once more and otherwise skipped, without losing the others.</p>
        <p>In both the PDF and spreadsheet <em>Entities</em> views, <em>Expand all</em> and <em>Collapse all</em> open or close every type's table, and genes and chemicals get their <em>Other IDs</em> next to the tagger's ID: for genes (named by STRING / Ensembl protein IDs) the symbol, NCBI Gene, Ensembl gene, UniProt and the organism's own database (HGNC, MGI, RGD…) from MyGene.info; for chemicals (PubChem CIDs) ChEBI, ChEMBL, DrugBank, CAS and InChIKey from PubChem. They are in the Excel and CSV exports too, one column per database. If PubChem does not answer for some chemicals, a note says how many have the tagger's ID only, and <em>Look up again</em> asks for those again. Other types already carry their usual ID (GO, NCBI Taxonomy, Disease Ontology, BRENDA Tissue Ontology, ENVO, HP/MP).</p>
        <h3>From expression data</h3>
        <p>Upload a genes × samples matrix (counts, TPM, intensities or log values). Five ways to explore it: <strong>co-expression clusters</strong> — the most variable genes clustered by correlation and shown as a heatmap of z-scores; tick one or more clusters (or click them on the heatmap) to select their genes, and tick again to remove them; <strong>gene map</strong> — a PCA of the genes' profiles where you lasso or box-select genes; <strong>compare two groups</strong> — assign samples to groups A and B and Flame runs a Welch t-test per gene (Benjamini–Hochberg) and opens the result in the volcano selector, from which you can also save all genes as a ranked list for GSEA; <strong>correlation</strong> — type a gene and Flame correlates it with every other gene by Pearson, Spearman and Kendall (BH-adjusted per method; Kendall exact below 50 samples), plotted as r against −log10 FDR. Genes passing |r| and FDR cut-offs with every chosen method, in the same direction, are the <em>consensus</em> co-expressed genes: select them on the plot, save them as a list, or save all genes ranked by their correlation for GSEA. Click a gene on the plot or in the table to see both genes' expression across the samples (one point per sample, coloured by groups A and B) with each method's coefficient and p-value; <em>Two genes</em> does the same for any pair you type; <strong>boxplots</strong> — compare genes between two or three groups of samples (Welch t-test or Wilcoxon; for three groups Welch ANOVA or Kruskal–Wallis plus Holm-adjusted pairwise tests). In the cluster and gene-map views the <strong>Selected genes</strong> table lists every picked gene with its cluster before you save. <Example kind="expression">Example</Example></p>
        <h4>Survival</h4>
        <p>The <strong>Survival</strong> view (also opened with <em>Survival analysis (two tables)</em>) takes two tables, each dropped in its own box: the expression table (genes × samples) and the survival table (samples × time, event and other clinical columns). It draws <strong>Kaplan–Meier curves</strong> of the samples split by a gene's expression (high vs low at the median, top vs bottom third or quarter, top n %, or the best cut-off, whose p-value is optimistic) or grouped by a clinical column such as stage: censoring ticks, optional 95% confidence bands (log-log, Greenwood), numbers at risk, median survival, the log-rank test and, for two groups, the Cox hazard ratio. The curves download as a table (TSV or CSV: every time point of each curve with the numbers at risk, events, censored, survival and its 95% CI; Excel adds the number at risk at the axis ticks and the summary with the tests). It also finds the genes whose expression is linked to outcome; click one in their plot to see its curves. Add a <strong>clinical table</strong> with one row per sample: the sample names first (as in the expression table; TCGA barcodes are matched by patient), a follow-up time (days or months) and an event column (1/0, TRUE/FALSE, dead/alive, or cBioPortal codes such as <code>1:DECEASED</code>). Flame guesses the columns (e.g. OS_MONTHS and OS_STATUS) and you can change them. Each gene gets a univariate <strong>Cox proportional-hazards model</strong> on its standardized expression (Breslow ties): a hazard ratio per standard deviation with its 95% CI, a Wald p-value and a Benjamini–Hochberg q-value. HR above 1 means higher expression goes with shorter survival. <em>Stratify by</em> a column such as stage or batch to compare samples only within each group (a stratified Cox model), which removes that variable's effect. Keep the poor-prognosis (HR &gt; 1) or good-prognosis (HR &lt; 1) genes below a q-value cut-off, or every gene ranked by its Cox z-score as a ranked list for GSEA. Two things to keep in mind: in many cancers the strongest prognostic genes are proliferation genes, so cell-cycle terms often dominate; and the endpoint matters (the TCGA Clinical Data Resource, Liu et al. 2018, Cell 173:400, advises progression-free interval over overall survival for several cancer types). Expression tables of up to 20 MB are accepted. <Example kind="survival">Survival example (liver cancer, TCGA)</Example></p>
        <h3>From microRNAs</h3>
        <p>Paste microRNAs (up to 2,000) and get their target genes. <em>Experimentally supported</em> targets come from TarBase v9 and miRTarBase (served by miREvidence), for the organism's own microRNAs; choose the evidence: <em>strong</em> (reporter assay, western blot or qPCR: the default), <em>direct binding</em> (reporter assay or CLIP) or <em>all</em> (including high-throughput screens, many more targets). Pairs with only contradicting (non-functional) evidence are left out. <em>Predicted</em> targets are miRDB v6 (MirTarget score &gt; 80, via MSigDB), mapped through orthologs for organisms other than human. Each microRNA's experimentally supported targets are kept on the server for 30 days, so searching it again is quick. If miREvidence is down, busy, does not cover the organism or takes longer than two minutes, Flame shows the miRDB predictions instead and says why. The microRNAs read before the two minutes ran out are kept, so searching again continues from there. Interactions miREvidence fails to serve are left out and counted, and asked for again after 10 minutes. miREvidence serves at most 101,000 interactions per microRNA, and Flame says when one has more. A gene's count is the number of distinct mature microRNAs that target it, so two spellings of one microRNA count once. Keep genes targeted by several of your microRNAs — they are the most likely to be regulated — or click one microRNA to take only its targets, then run enrichment on them. <Example kind="mirna">Example</Example></p>
        <h3>Combining lists (UpSet)</h3>
        <p>Open it with <strong>Combine lists</strong> on the Input tab, or tick lists on the left and press <strong>Compare selected</strong>. Pick 2–6 lists with the same organism and ID type. The UpSet plot shows each list's size on the left and one bar per combination, with dots marking the lists involved.</p>
        <ul>
          <li><strong>Each bar shows</strong> — <em>Only in</em>: IDs in exactly those lists and no other (the parts never overlap); <em>Shared by</em>: IDs common to those lists, whatever the others contain; <em>Union of</em>: IDs in at least one of them.</li>
          <li><strong>Select bars</strong> — click one or more bars; click again to remove one.</li>
          <li><strong>Set operations on all lists</strong> — <em>Intersection</em> (in every list), <em>Union</em> (in any list), <em>XOR</em> (in exactly one list), <em>In 2 or more</em> and <em>Not in all</em> select the matching bars for you.</li>
          <li><strong>See the IDs</strong> — every selected bar is listed and opens to show its own IDs; the table below lists each selected ID once with the lists it is found in. Copy or download them.</li>
          <li><strong>Save</strong> — <em>Save list</em> stores the combined selection as a new list. <em>Copy table</em>, <em>Excel</em> and <em>TSV</em> export every combination, and <em>⤓ Image</em> the plot.</li>
        </ul>
        <p><Example kind="upset">Example</Example></p>
        <h3>From public resources</h3>
        <ul>
          <li><strong>From interactors</strong> — paste seed genes (or pick one of your lists), choose the organism and one or more databases. <em>STRING</em> gives functional or physical partners above a confidence you set; tick only some evidence types (for example experiments and databases) and Flame recomputes the confidence from those alone, as STRING does. <em>OmniPath</em> (human, mouse, rat) gives curated signalling partners with direction and sign: choose upstream regulators of your genes, downstream targets, or both, and the datasets (core signalling, kinase–substrate, ligand–receptor, TF–target). <em>IntAct</em> gives experimentally detected partners above a lowest MI-score, with their detection methods and articles. With several databases, partners are merged and ranked by how many databases list them. The table says which seeds each partner connects to, and <em>Interactions</em> lists every pair. <em>Include my seed genes</em> adds the seeds without a value, so a list saved with scores leaves them out. When a limit cuts partners, the note says how many and what to raise. <Example kind="interactors">TP53 and MDM2 example</Example></li>
          <li><strong>From a pathway or GO term</strong> — choose a database, search, and pick one result to get all its genes. <em>Reactome</em>: the proteins taking part in a pathway's reactions (15 species). Proteins of other species, such as the viral proteins of infection pathways, are left out and counted in a note. <em>NDEx</em>: the genes of a published network (NCI-PID, SIGNOR, WikiPathways, Cancer Cell Maps and networks from papers), ranked by their number of links. <em>Gene Ontology</em>: the genes annotated to a term in QuickGO, with or without its child terms, from all evidence, manual curation only (no electronic IEA annotations) or experiments only. For human, mouse and rat only reviewed (Swiss-Prot) proteins are counted. For other species unreviewed UniProt entries count too, except those with no gene name. Flame reads every matching annotation up to QuickGO's limit of 2,000,000. Above that, the note gives shown/total and how to narrow the term. Or, with <em>GO-CAM models</em>, the genes of a curated causal model that uses the term. <Example kind="pathway">Apoptosis example</Example></li>
          <li><strong>From a disease</strong> — search a disease or trait. Tick the <em>databases to search</em> (Open Targets, DisGeNET, OMIM, Orphanet, ClinVar, Jensen DISEASES, GWAS Catalog; <em>Select all</em> / <em>None</em>) — fewer databases answer faster. Results come as two tables, diseases and gene sets. Click a name to open it alone, or tick several rows and press <em>Get genes of selected</em>: their genes are merged and ranked by how many of the ticked results list each gene. <em>Back to results</em> returns to the tables with your ticks kept. Disease genes come from the Open Targets Platform, ranked by an overall score that combines genetics (GWAS, rare variants), somatic mutations, known drugs, expression, literature and animal models; keep the scores to get a ranked list for GSEA. <em>GWAS variants</em> lists the GWAS Catalog associations (p ≤ 5e-8) with their mapped genes, and can send the variants to a full variant analysis. Gene sets from DisGeNET, OMIM, Orphanet, ClinVar, Jensen DISEASES and the GWAS Catalog are matched by name (via Enrichr's libraries). <Example kind="disease">Asthma example</Example></li>
          <li><strong>From PubMed articles</strong> — give PMIDs, or a PubMed search (the most relevant articles are used). Genes come from NCBI Gene's links to the articles (gene2pubmed: curated links and GeneRIFs) and are ranked by the number of articles. To find gene names in the text itself, use <em>From text</em>. <Example kind="pubmed">PubMed example</Example></li>
          <li><strong>From a GEO dataset</strong> — search a GEO series (GSE52778) or keywords. RummaGEO (Marino et al. 2024) re-analysed thousands of human and mouse series from ARCHS4 with limma-voom; each pair of sample groups gives an up and a down signature, shown with the groups compared. <Example kind="geo">GSE52778 example</Example></li>
          <li><strong>From nutrients &amp; foods</strong> — type a nutrient, food compound or food (curcumin, vitamin D, folic acid, green tea, olive oil…). Flame asks live databases and shows each in its own tab: <em>CTD</em>, curated interactions from the literature (genes whose expression, activity or binding the compound or food changes; filter to genes it raises or lowers; human genes, or human, mouse and rat), ranked by number of publications; names CTD does not know are looked up as MeSH headings (omega-3 → Fatty Acids, Omega-3); <em>ChEMBL</em>, human proteins with measured activity of the compound (best pChEMBL); <em>UniProt</em>, enzymes, transporters and binding proteins annotated with the compound (via its ChEBI entry); <em>GEO studies</em>, a consensus of the RummaGEO signatures of GEO experiments whose title names the compound (each treated-vs-control contrast oriented by its sample-group names; genes ranked by how many studies change them in the same direction, e.g. CYP24A1 up in 7 of 11 vitamin D studies); <em>LINCS L1000</em>, the genes the compound raises or lowers in human cell lines (its L1000 consensus signature; vitamin D is looked up as calcitriol, vitamin A as tretinoin); and <em>GWAS traits</em>, diet and nutrient traits (vitamin D level, coffee consumption…) whose GWAS Catalog genes you can open. <em>All sources</em> ranks genes by how many sources list them. Specialised nutrigenomics databases (NutriGenomeDB, NutriOmics, FooDrugs, DietRx, FooDisNET) have no programmatic access, so they are not queried; the GEO and L1000 sources cover the same kind of expression evidence through public APIs. CTD now asks for a human check and is off by default. <Example kind="nutrition">Curcumin example</Example></li>
          <li><strong>From TCGA</strong> — cancer genes from The Cancer Genome Atlas (PanCancer Atlas, 32 cancer types), through the cBioPortal API. Choose a cancer type and what to get: the <em>most mutated genes</em> (share of sequenced tumours with a protein-changing mutation), <em>copy-number changes</em> (genes amplified or deeply deleted), genes <em>co-expressed with a gene</em> (Spearman correlation of RNA-seq across the tumours; positive, negative or both), or <em>compare two groups</em> of tumours: each group is defined by clinical data (subtype, stage, sex, survival status… tick one or more values) or by the mutation status of a gene (e.g. TP53 mutant vs wild type), and the genes differentially expressed between them are listed with log2 fold change and q-value (Benjamini–Hochberg), or all genes ranked by fold change for GSEA; or <em>tumour vs normal</em>: genes higher or lower in primary tumours than in adjacent normal tissue of the same TCGA project (precomputed from the GDC STAR counts with limma-voom, Benjamini–Hochberg q-values; the 16 cancer types with at least 9 normal samples), filtered by direction, |log2 fold change| and q-value, or every gene ranked by fold change for GSEA. <em>Import a MAF file</em> reads a Mutation Annotation Format file (e.g. from the GDC Data Portal; .gz too) in your browser, without uploading it, and ranks genes by the share of samples with a mutation. <Example kind="tcga">TCGA example</Example> (breast cancer subtypes)</li>
          <li><strong>From ClinVar</strong> — a gene (<code>APOE</code>), a condition (<code>cystic fibrosis</code>), rsIDs, ClinVar accessions (<code>VCV000017864</code>) or any ClinVar search, optionally keeping only pathogenic or likely pathogenic variants. Shows each variant's genes, location, consequence, clinical classification, review status and conditions; save the genes as a list (ranked by number of variants), or annotate the variants that have an rsID in full (Ensembl VEP, gnomAD, GWAS traits) with <em>Annotate variants</em>. <Example kind="clinvar">ClinVar example</Example></li>
        </ul>
        <p>Each source ranks its genes (score, number of articles or variants) where it can, and lists them in a table. <em>Keep the top N</em> (number box or slider) chooses how many are saved; highlighted rows and coloured bars are the genes that will be saved. To hand-pick genes instead, tick them in the table or click their bars in the bar chart (click again to remove); <em>Back to top N</em> returns to the automatic choice. Only your query is sent to the service; if a service is down, the message names it.</p>
      </>
    ),
  },
  {
    id: 'formats',
    title: 'Input files and formats',
    body: <FormatsTopic />,
  },
  {
    id: 'tools',
    title: 'Tools and annotation sources',
    body: (
      <>
        <p>Flame runs established enrichment services and harmonises their output so you can compare them:</p>
        <table className="table">
          <thead><tr><th>Tool</th><th>Strengths</th></tr></thead>
          <tbody>
            <tr><td>g:Profiler</td><td>Broad source coverage (GO, KEGG, Reactome, WikiPathways, TRANSFAC, miRTarBase, HPA, CORUM, HP) and the g:SCS correction.</td></tr>
            <tr><td>STRING</td><td>Over 12,000 organisms; also literature (PubMed), protein domains, tissues and diseases.</td></tr>
            <tr><td>Enrichr</td><td>Large curated libraries for human, mouse, fly, yeast, worm and fish.</td></tr>
            <tr><td>WebGestalt</td><td>Disease and drug databases (DisGeNET, OMIM, DrugBank, GLAD4U).</td></tr>
            <tr><td>PANTHER</td><td>PANTHER pathways and protein classes with Fisher's exact test.</td></tr>
            <tr><td>GeneCodis</td><td>Regulatory annotations (transcription factors, miRNAs) and co-annotation.</td></tr>
            <tr><td>Reactome</td><td>Reactome's own Analysis Service (Fabregat et al. 2017; Ragueneau et al. 2026): the most current Reactome release, curated human pathways and inferred pathways for 13 other species, including disease pathways. Each pathway opens in the Reactome browser with your genes highlighted. Uses the whole Reactome universe (no custom background). <Example kind="reactome">Example</Example> Reactome tests <em>entities</em> (proteins with their forms, and complexes), not genes: a pathway's size and the term coverage count entities, and fold enrichment is left empty because it cannot be calculated from what Reactome reports.</td></tr>
            <tr><td>clusterProfiler</td><td>Runs locally for 20 organisms, on current databases: <strong>GO</strong> with <code>enrichGO</code> / <code>gseGO</code> on the organism's Bioconductor annotation package (human, mouse, rat, zebrafish, fly, worm, yeast, cow, dog, chicken, pig, macaque, chimpanzee; MSigDB's GO for the others); <strong>KEGG</strong> with <code>enrichKEGG</code> / <code>gseKEGG</code> on the current pathways downloaded from KEGG (refreshed weekly); and every other source from the Molecular Signatures Database, H and C1–C9 (Hallmark, positional, curated incl. Reactome, WikiPathways, KEGG MEDICUS, BioCarta, PID and chemical/genetic perturbations, TF and microRNA targets, computational cancer sets, HPO, oncogenic, immunologic and vaccine-response, cell types, computational perturbations), using MSigDB's own mouse collections for mouse. Each run lists the database versions it used. The only tool that also does <Link to="/help/gsea">GSEA</Link> on ranked lists.</td></tr>
          </tbody>
        </table>
        <p>MSigDB gene sets are downloaded once per organism on first use and then cached, so the first clusterProfiler run for an organism takes longer.</p>
        <p>The New run panel lists your lists with checkboxes: tick several (or press <em>Run enrichment on selected</em> in the lists panel) to run the same tools and settings on each of them; the footer shows the number of runs that will start. If the lists are from different organisms, a tool that does not support one of them is skipped for that list and reported.</p>
        <p>In the New run panel, sources that none of the selected tools offer are greyed out, and coloured dots show which tools provide each source. Tools that do not support the list's organism cannot be selected.</p>
        <h3>Your own pathway sets (custom gene sets)</h3>
        <p>A GMT file is a collection of named gene sets — your own pathways, published signatures, or a collection Flame does not offer. Upload it in the <strong>New run</strong> panel, under <em>Which tools → Your own pathway sets → + Upload GMT</em> (one set per line: ID, description, genes — tab separated), and tick it there; Flame tests your list against it as a separate run, beside the tool runs. With an ordinary list it is tested for over-representation; with a ranked list in a <Link to="/help/gsea">GSEA</Link> run, each set becomes its own GSEA run (see <em>+ Paste a signature</em> for a single gene set). It is not one of your gene lists and not a background: a background is uploaded or chosen under <em>Background</em> in the New run panel (see below). They are tested with a hypergeometric test and Benjamini–Hochberg correction; the universe is all genes in the file unless you choose a background list.</p>
      </>
    ),
  },
  {
    id: 'parameters',
    title: 'Parameters explained',
    body: (
      <>
        <h3>Significance threshold and correction</h3>
        <p>Testing hundreds of terms at once produces false positives by chance, so p-values are corrected for multiple testing. Flame keeps terms whose corrected p-value is below the threshold (0.05 by default). FDR (Benjamini–Hochberg) is the usual choice; Bonferroni is stricter; g:SCS is g:Profiler's method that accounts for the structure of GO.</p>
        <h3>Background</h3>
        <p><strong>Set automatically when Flame knows it.</strong> A list saved from a volcano plot, a 2D plot or an expression matrix (or split from a ranked list) is compared with the genes of that table: Flame keeps them once as a list named <em>Measured genes: …</em> and chooses it under <em>Background</em>. A table with fewer than 2,000 genes, or with less than twice the genes of your list, is not used, because it may hold only the significant genes. You can always choose another background or the whole genome.</p>
        <p><strong>Why it matters.</strong> A list from a sample can only hold genes that are active in that sample. Against the whole genome, even random genes of the sample look enriched, and because the tools share annotation databases they can all report the same false terms. Agreement between tools does not protect against a wrong background.</p>
        <p>The background (statistical universe) is the set of genes that <em>could</em> have appeared in your list. By default tools use all annotated genes of the organism. If your experiment measured only some genes (e.g. those expressed in a tissue, or present on an array), use them as the background — this gives more realistic p-values.</p>
        <p>In the <strong>New run</strong> panel, under <em>What to analyse → Background</em>, press <strong>Upload a background list…</strong> and paste the IDs or choose a file (.txt, .csv or .tsv; one ID per line, or a table with the IDs in its first column — tick <em>Skip the first row</em> for a header). A background can hold up to 60,000 IDs, of the same kind and organism as your lists. It is then used by every chosen tool that accepts one: g:Profiler, STRING, WebGestalt, PANTHER, GeneCodis, clusterProfiler and your own gene sets (GMT). Enrichr and Reactome cannot use your own background, so they cannot be picked while one is chosen (choose <em>Whole genome</em> to use them). <em>Start from one of your lists</em> loads the IDs of a list already in your workspace, and <em>Load example</em> gives the background of the gene-list example (every gene measured in liver tumours vs normal liver). Each tool keeps only the background IDs it can map, so the background size it reports can be smaller than your file. To give one tool another background (or the whole genome), open <em>Show per-tool settings</em>. Any list of the same organism can also be chosen as the background; uploaded backgrounds are not offered as lists to analyse.</p>
        <h3>ID conversion</h3>
        <p>Each tool needs IDs in its own format. Flame converts automatically (to Ensembl, Entrez or STRING IDs as needed) and maps hits back to your original IDs. <em>Run details</em> shows how many IDs were mapped and which were not.</p>
      </>
    ),
  },
  {
    id: 'results',
    title: 'Reading the results',
    body: (
      <>
        <p>The <strong>Parameters</strong> box at the top of the right-hand column (above <em>Selected</em>) lists how the run was made: ORA or GSEA, tool, input list (IDs and how many were mapped), organism, background (or, for GSEA, the ranked genes and the gene-set sizes), sources, significance cut-off, number of significant terms and date. <em>Copy</em> puts them on the clipboard as text, for a methods section or a lab notebook; <em>All details…</em> opens <em>Run details</em>. Click its title to fold it; Flame remembers this. The result windows of the other analyses (transcription factors, kinases, drugs, network modules, robustness) and the variant analyses have the same box, with their own settings.</p>
        <p>Every view shows the top terms after your filters (20 by default, change it with <em>Show</em> and <em>by</em>). The ranking (<em>by</em>) is the same for all views, most significant first unless you choose another, so the table and every plot show the same terms; each plot then orders its rows by its own axis (the dot plot by gene ratio, the bar chart by bar length). The <strong>source tabs</strong> above the views show <em>All sources</em> together or one annotation source at a time (GO:BP, GO:CC, GO:MF, KEGG…), each with its number of terms; a source tab applies to every view, and <em>top 20</em> then means the top 20 of that source. The <em>Sources</em> chips in the filters do the same for any mix of sources. The comparison page has the same source tabs. Term statistics:</p>
        <dl className="details">
          <dt>P-value</dt><dd>Corrected significance — smaller is stronger evidence.</dd>
          <dt>Genes found</dt><dd>How many of your genes are annotated to the term.</dd>
          <dt>Term size</dt><dd>How many genes the term has in total.</dd>
          <dt>Gene ratio</dt><dd>Genes found ÷ size of your list.</dd>
          <dt>Coverage %</dt><dd>Genes found ÷ term size × 100 — how much of the term your list covers.</dd>
          <dt>Fold enrichment</dt><dd>How many times more often the term appears in your list than expected by chance. Needs the background size, which some tools do not report.</dd>
        </dl>
        <h3>Views</h3>
        <ul>
          <li><strong>Dot plot</strong> — one row per term; x = gene ratio (or fold enrichment / coverage), dot size = genes found, colour = significance. Look for large, dark dots on the right.</li>
          <li><strong>Bar chart</strong> — the most significant terms. <em>Colours</em>: by source (default), shaded by significance (OrRd, Viridis, Cividis or Magma, with a colour bar, as in the dot plot), or one colour of your choice.</li>
          <li><strong>Lollipop plot</strong> — the dot plot's terms drawn as sticks: one row per term, a stick from 0 to its gene ratio (or fold enrichment / coverage, or NES for GSEA), the head size = genes found, colour = significance. It shares the dot plot's ranking, x axis, significance palette (including <em>Blue → red</em>) and the colours chosen with the <em>Colours</em> button, so both plots always show the same terms in the same order. Its own options: sticks of −log10 p, colours by source, by direction on an up &amp; down figure or one colour, heads of one size, and grey sticks. Like the dot plot and bar chart, it draws the up- and down-regulated terms of a volcano pair together, can be drawn one plot per source, and has the <em>Aa Text</em> and <em>Image</em> buttons.</li>
          <li><strong>Scatter</strong> — significance against coverage; terms at the top right are both significant and well covered.</li>
          <li><strong>Heatmap T×G</strong> — which genes drive which terms; genes shared by many terms appear as filled columns.</li>
          <li><strong>Heatmap T×T</strong> — overlap between terms (your genes found in both terms ÷ your genes found in either, Jaccard %). Blocks of high similarity are redundant terms describing one process.</li>
          <li><strong>Heatmap G×G</strong> — how many terms each pair of genes shares.</li>
          <li><strong>Networks</strong> — the same relations as graphs. For term–term and gene–gene networks raise the cut-off to keep only strong links. See <em>Network layouts and style</em> below.</li>
          <li><strong>Sankey</strong> (under <em>More views</em>) — flows from genes through terms to annotation sources. The 40 genes in most terms are shown; the rest are grouped as <em>Other genes</em>. Wide flows mark genes that drive many terms.</li>
          <li><strong>Chord diagram</strong> — each arc is a term, ribbons join terms that share genes. Thick ribbons between arcs point to redundant terms.</li>
          <li><strong>Circos (bundled)</strong> — terms grouped by annotation source around a circle with your genes in their own sector; term–gene links are bundled (hierarchical edge bundling) so genes shared by many terms show as thick bundles. Outer bars: −log10 p for terms, share of terms for genes. Hover to trace links, click to select, adjust the bundling strength with the slider.</li>
          <li><strong>Hive plot</strong> — one axis for genes and one per annotation source, nodes ordered by rank. Useful to see whether the same genes drive terms in different sources.</li>
          <li><strong>Table</strong> — every statistic, sortable, with links to the source databases.</li>
          <li><strong>GSEA enrichment plot</strong> (GSEA runs) — the classic running-score figure per term; see <Link to="/help/gsea">Ranked lists (GSEA)</Link>.</li>
        </ul>
        <h3>Up- and down-regulated genes together</h3>
        <p>When a run's list is the up- or down-regulated half of a pair saved from a volcano plot (<em>Save and continue to GO enrichment</em>) or split from a list with scores (see below; the lists carry ▲ up / ▼ down badges), and the other half has a finished run of the same tool and annotation sources, the dot plot and bar chart get an <strong>Up &amp; down</strong> switch:</p>
        <ul>
          <li><strong>One figure</strong> — the top terms of each list by the chosen ranking. Terms of the up-regulated genes are at the top with their values to the right; terms significant in both lists are in the middle, drawn on both sides (down to the left, up to the right); terms of the down-regulated genes are at the bottom, always to the left. Faint lines separate the three groups; the axis is centred on zero and labelled with positive values on both sides. Bars are coloured by direction (or by source or significance); in the dot plot up terms are circles and down terms diamonds.</li>
          <li><strong>Two panels</strong> — the two lists as two separate figures, each with its own image export.</li>
          <li><strong>This list only</strong> — the usual single-list view.</li>
        </ul>
        <p>If the other half has no finished run yet, a note links to the up &amp; down GO enrichment step, which runs the chosen tools on both lists at once.</p>
        <p><strong>From a list with scores.</strong> You do not need a volcano plot: upload <em>IDs with scores</em> (e.g. log2 fold changes) in Paste or upload, then open <strong>New run</strong> with that list and press <strong>Up &amp; down enrichment…</strong>. Genes with a score above the cut-off (default 0) form the up list and those below its negative the down list, strongest first and at most 20,000 each; they are saved as a linked ▲ up / ▼ down pair and the up &amp; down step opens.</p>
        <h3>Network layouts and style</h3>
        <p>The <em>Layout</em> menu offers two kinds of layout. <strong>Static</strong> layouts (force-directed, Kamada–Kawai, GraphOpt, MDS, tree, star, circle, grid) are computed once on the server; drag nodes to adjust them. <strong>Interactive</strong> layouts run in your browser with vis-network: three physics solvers (Barnes–Hut, Force Atlas 2, repulsion), hierarchical repulsion, and a <em>hierarchical (layered)</em> layout that puts the most connected nodes first.</p>
        <p><em>Network style</em> sets, without re-running anything:</p>
        <ul>
          <li><strong>Layout</strong> — spacing; for physics, whether to freeze once settled, and buttons to simulate or stop; for hierarchical, the direction and how levels are ordered.</li>
          <li><strong>Nodes</strong> — shape (by type, or dot, box, ellipse, diamond, star, hexagon and more), size fixed or by number of connections, labels, label size and outline, shadows.</li>
          <li><strong>Edges</strong> — straight or curved (dynamic, continuous, clockwise, Bézier and others), width by weight, opacity, dashes, and <strong>bundling</strong>: a slider from off to 100% that draws edges running the same way together (force-directed edge bundling, Holten &amp; van Wijk 2009), which untangles dense networks. The bundles are computed for the current layout and again after you move nodes; networks with more than 1,500 edges are drawn unbundled, and the network says so.</li>
          <li><strong>Interaction</strong> — zoom buttons and arrow keys, node dragging, hiding edges while panning (faster for large networks).</li>
          <li><strong>Clusters</strong> — <em>Group hubs</em> collapses each highly connected node with its neighbours; <em>Group leaves</em> folds nodes with a single link into their neighbour. Double-click a cluster to open it, or <em>Open all</em>.</li>
        </ul>
        <p>The same options are available for every network in Flame: the STRING protein network (Regulators &amp; drugs), the X2K and protein-module networks, and the Compare network. Style choices are kept for the browser session; ⤓ Image saves the whole network or the current view.</p>
        <h3>Open in Arena3D or NORMA</h3>
        <p><em>Arena3D ↗</em> (network, heatmap, Sankey, chord and hive views) opens the view in <a href="https://www.arena3d.org/" target="_blank" rel="noopener noreferrer">Arena3D</a> as a 3D multilayer network: the terms of each annotation source on their own layer and the genes on another. <em>NORMA ↗</em> (network views) opens it in <a href="https://normaviz.org/" target="_blank" rel="noopener noreferrer">NORMA</a>, with terms drawn as annotated groups. Only the shown network (term names, IDs and genes) is sent; the link opens in a new tab and expires after a while (one hour for Arena3D).</p>
        <h3>Pathway maps and gene pages</h3>
        <p>Open a selected term in the <em>Selected</em> panel to see its pathway links: for KEGG terms, the organism's KEGG map with <strong>your genes highlighted</strong> (gene IDs are mapped through NCBI Gene to KEGG with the KEGG API; for ranked lists, red = positive score, blue = negative); for Reactome terms, the Pathway Browser with your genes flagged; WikiPathways diagrams; QuickGO, AmiGO and HPO pages; and searches for the same biology in KEGG, Reactome, WikiPathways and Pathway Commons. Click any gene to open it in the Ensembl or UCSC genome browser, NCBI Gene, UniProt and, for human genes, GeneCards, gnomAD, ClinVar, GTEx and the Human Protein Atlas.</p>
        <h3>Reducing redundancy</h3>
        <p>Enrichment results repeat themselves: a GO term and its parents and children are often all significant with nearly the same genes. Four tools help, from the lightest to the strongest:</p>
        <ul>
          <li><strong>Reduce redundancy</strong> (in the filters) keeps one representative term for each group of similar terms. Terms are taken from the most to the least significant; each one not yet covered becomes a representative and absorbs the less significant similar terms of the same source. The table marks representatives with <em>+N similar</em> (click it to list the merged terms), and every plot, and <em>top N</em>, then work on the representatives. Choose what <em>similar</em> means:
            <ul>
              <li><strong>Shared genes</strong> (default): the two terms share at least the chosen share of the genes of your list found in them (Jaccard index; 50% by default). Works for every source (GO, KEGG, Reactome, your own gene sets…).</li>
              <li><strong>GO semantic similarity</strong>: the two GO terms are close in the Gene Ontology graph (Wang measure, as computed by GOSemSim), the measure and default cut-off (0.7) of clusterProfiler's <em>simplify()</em>. It does not depend on your genes. Other sources are left as they are.</li>
              <li><strong>REVIGO</strong>: the REVIGO web service (Supek et al. 2011) groups the GO terms with a semantic measure of your choice (SimRel, Lin, Resnik or Jiang) and how often each term annotates genes of your organism, and picks the representatives. The resulting list can be large (similarity 0.9), medium (0.7), small (0.5) or tiny (0.4). Only the GO IDs and p-values are sent to revigo.irb.hr, which accepts only unencrypted HTTP. Other sources are left as they are.</li>
            </ul>
            Lower cut-offs give fewer, broader groups.</li>
          <li><strong>Hide very broad terms</strong> removes terms with more than 1,000 genes (such as <em>biological regulation</em>); <em>More filters → Term size</em> sets any range.</li>
          <li>The <strong>Themes</strong> view groups related terms and names each group, without hiding any term.</li>
          <li><strong>GO Slim</strong> sources (New run → Where to look) test a short list of broad GO terms in the first place.</li>
        </ul>
        <h3>Search syntax</h3>
        <p>Words must all appear (<code>immune response</code>); use quotes for exact phrases (<code>"cell cycle"</code>), <code>OR</code> for alternatives (<code>apoptosis OR autophagy</code>) and a minus sign to exclude (<code>-mitotic</code>).</p>
        <h3>Selecting and exporting</h3>
        <p>Click (shift-click to add) or box/lasso-select terms in any view; they collect in the <em>Selected</em> panel with their genes and database links, and stay selected when you switch views. Below them, the <strong>Genes</strong> list ranks every gene of the selected terms — by how many selected terms contain it, by how many significant terms contain it (the default when one term is selected), by its score in your list (ranked lists) or by its position in your list. Click a gene to see its terms, open it in gene databases, or add every significant term that contains it.</p>
        <p><strong>Themes</strong> group overlapping terms that share most of their genes (Jaccard index ≥ the cutoff, Louvain communities), name each theme after its most significant term and summarise it with keywords. The <strong>word cloud</strong> sizes each word of the term names by the summed −log10 p of the terms that use it; click a word to select those terms.</p>
        <p><strong>Figures for a paper.</strong> <em>Aa Text</em> beside a chart sets the font, size, bold and colour of titles, axes, legend and colour bars, and of the labels in the plot, for every chart at once. In the <em>Image</em> dialog, <em>Figure size</em> draws a chart at an exact width and height: the text keeps its size, so figures saved at the same scale have equal text (for example, 16 px text and 8.25 px per printed mm give 5.5 pt). Written on the plot when ticked: the numbers of genes on a volcano plot, the statistics of a correlation, the test of a bench figure. <em>+ Highlight</em> colours the compounds you name; UpSet plots, compounds and X2K networks can show only the largest or most connected items. In <em>Network style</em>, <em>Keep names apart</em> moves nodes until no name is covered. A network opens with the same layout every time.</p>
        <p>Every table lists the genes behind each term (all of them, as in Flame 2.0). Export tables, selections and analysis results as <strong>Excel</strong> workbooks — one sheet with all terms plus one sheet per annotation source (GO:BP, KEGG, Reactome…), with the genes of every term — or as CSV, HTML or print/PDF. Every figure has an <strong>⤓ Image</strong> button: save it as PNG, SVG (vector), PDF, JPEG, WebP or TIFF (lossless, with the dpi recorded, as journals ask), at 1×–4× resolution (96–384 dpi), on the theme colour, white or a transparent background, with or without its legend and the selection highlighting. Next to it, <strong>Aa Text</strong> lets you write the chart's title and its x and y axis titles (empty keeps the chart's own), and sets the font and the size, bold, italic and colour (grey by default: preset colours, or the rainbow circle for any colour, R G B or hex) of titles, x and y tick labels (and the angle of the x labels) and legends. The styles apply to all charts, are remembered in this browser and saved with a session; the Bench Data figure uses the same styles. Changes to filters, view settings and the selection can be undone and redone with the ↶ ↷ buttons or <kbd>Ctrl</kbd>/<kbd>⌘</kbd>+<kbd>Z</kbd> and <kbd>Shift</kbd>+<kbd>Ctrl</kbd>/<kbd>⌘</kbd>+<kbd>Z</kbd>. SVG and PDF files are vector graphics with real text, sharp at any size and editable in Illustrator or Inkscape; PDF text is set in Liberation Sans, which has the widths of Arial. Only heatmap cells and the points of very large scatter plots (over 5,000 points) are kept as an image inside them.</p>
        <p><Example kind="demo">See live sample output</Example></p>
      </>
    ),
  },
  {
    id: 'compare',
    title: 'Comparing runs',
    body: (
      <>
        <p>Comparing runs shows how far different tools — or different lists — agree. Terms are matched by their identifier across runs.</p>
        <ul>
          <li><strong>Combined p-value</strong> — for terms found by more than one active run, Fisher's method combines their p-values (χ² with 2k degrees of freedom). It assumes independent tests, and runs of the same list are not independent, so read it as an exploratory score, not as a p-value to report.</li>
          <li><strong>Agreement</strong> — how many of the active runs found the term, out of the runs that searched its annotation source. Not every tool offers every source: a KEGG term found by three of the four tools that searched KEGG has an agreement of 3/4, also when eight tools are compared. The same rule applies to the consensus rank and to the statistics.</li>
          <li><strong>Overview</strong> — per run: terms found, terms found only by that run, and "consensus blockers" (terms this run searched for and missed, but every other run that searched their source found). Summary cards count all distinct terms, the consensus (found by every run that searched their source, two or more) and single-run terms. Click any bar or card to select those terms.</li>
                    <li><strong>Overlap (UpSet)</strong> — bars count the terms for each combination of runs, with dots marking the runs involved and each run's total on the left. <em>Each bar shows</em>: <em>Only in</em> (found by exactly those runs), <em>Shared by</em> (found by all of them, whatever the others found) or <em>Union of</em> (found by at least one). Click one or more bars to select their terms; <em>Intersection</em>, <em>Union</em>, <em>XOR</em> (one run only), <em>In 2 or more</em> and <em>Not in all</em> select the matching bars across all runs. The selected terms go to the <em>Selected</em> panel, each selected bar opens to list its terms, and everything can be copied or exported.</li>
          <li><strong>Network (runs–terms)</strong> — an interactive network with the runs (tools or lists) as boxes and the shown terms as dots, linked when a run found a term. Shared terms sit between the runs that found them; terms unique to a run hang off it. Dot colour = annotation source, dot size = number of runs. Click a term to select it or a run to select all its terms; choose the layout and style as for the other networks.</li>
          <li><strong>Arena3D ↗</strong> and <strong>NORMA ↗</strong> (top right of a comparison) first ask what to send. <em>Arena3D</em> builds a 3D multilayer network: a <em>Tools</em> layer with the compared runs, one layer per term category you tick (GO:BP, GO:CC, KEGG…), and optionally a <em>Genes</em> layer; runs are linked to the terms they found and terms to their genes. <em>NORMA</em> draws the terms of the ticked categories as a network, linked when they share genes, with each run or tool as an <em>annotation group</em> — one hull per tool, so terms found by several tools sit in several hulls. In both, choose how many top terms to take from each category. Run names keep only letters, digits, spaces and ()_.- there, and the dialog shows the names the runs will get.</li>
          <li><strong>Chord</strong> — arcs are runs; ribbon width = number of terms two runs share.</li>
          <li><strong>Circos (bundled)</strong> — one sector per run holding the terms it found, in the same order in every run; bundled links join the same term across runs, so consensus terms form thick bundles and run-specific terms have none.</li>
          <li><strong>Table</strong> — every term with the runs that found it, each run's p-value and genes (or its rank in that run), the agreement and a <strong>consensus rank</strong>: each run ranks its terms by p-value, and Robust Rank Aggregation (Kolde et al. 2012) combines those ranks, so terms ranked high by several runs come first. A run that searched the term's annotation source but did not report the term counts it as last; a run that did not search the source is left out (<em>n/a</em> in the table).</li>
          <li><strong>Top terms</strong> — a publication-style figure of the terms the runs agree on: terms found by a majority of the runs that searched their source (at least two), or by at least a number of runs you choose, similar terms of the same source merged (<em>Merge similar terms</em>, by shared genes), one column per run with a dot coloured by the term's rank in that run, and bars on the right showing how many tools found the term or its consensus score. <em>Split by source</em> draws one panel per annotation source (GO:BP, KEGG…), each with its own top N and image export; the table of the shown terms exports as CSV.</li>
          <li><strong>Ranks</strong> — a bump chart of the best consensus terms: one line per term, its rank in each run (log scale). Flat lines at the top = terms all runs agree on; lines dropping to “not found” = terms some runs miss. Click a line to select the term. <Example kind="compare-tools">Compare six tools</Example></li>
          <li><strong>Themes</strong> — terms grouped into themes across runs, with the runs that support each theme (see <em>Results</em>).</li>
          <li><strong>Bubble plot</strong> — mean fold enrichment against combined significance; bubble size = agreement.</li>
          <li><strong>Heatmap</strong> — −log10 p per term and run; blank cells mean the run did not report the term.</li>
        </ul>
        <p><strong>KEGG maps.</strong> As in a run's results, a KEGG term's ID has a <em>● map</em> badge in the table, and the <em>Selected</em> panel lists the maps below the term's genes. The badge opens the organism's KEGG map with the genes of the active runs that found the term, <strong>coloured by run</strong> — red for genes every one of those runs found, one colour per run for the genes only that run found (blue, orange, green…), and pink for genes some of the runs found (three runs or more). The <em>Selected</em> panel also lists one map per run, as in that run's own results (red, or coloured by score for ranked lists), with the Reactome, ontology and search links of the other terms. A term only one run found opens that run's map. A map holds at most 400 genes; with more, a note under the maps says how many are left out.</p>
        <h3>Statistics</h3>
        <p>The <em>Statistics</em> tab measures how far the runs agree — whether they are different tools on the same list, the same tool on different lists, or different strategies (ORA vs GSEA):</p>
        <ul>
          <li><strong>Overlap</strong> — Jaccard index (shared ÷ all terms) and overlap coefficient (shared ÷ smaller set), as a heatmap for every pair of runs, on the terms of the annotation sources both runs searched; an <strong>MDS map</strong> places similar runs close together.</li>
          <li><strong>Rank agreement</strong> — Spearman ρ and Kendall τ on the terms both runs found: do they rank them in the same order? The <strong>concordance scatter</strong> plots −log10 p of one run against the other (box or lasso-select terms).</li>
          <li><strong>Concordance at the top</strong> — of each run's k best terms, the share the other run also has in its top k, for growing k.</li>
          <li><strong>Gene agreement</strong> — for shared terms, how similar the reported genes are.</li>
          <li><strong>Tests</strong> — McNemar (2 runs) or Cochran's Q (3+) for differences in which terms are detected; Kruskal–Wallis for term size (broad vs specific), on the terms only one run found, so that each term counts once; Friedman for significance, on the terms every run found (with two runs, the paired Wilcoxon test); a paired Wilcoxon test per pair for systematically stronger p-values. Pairwise p-values are Benjamini–Hochberg adjusted.</li>
          <li><strong>Terms per source</strong>, <strong>term-size</strong> box plots and an <strong>agreement</strong> histogram — click or select to collect the terms.</li>
        </ul>
        <p>Terms are matched by identifier, so runs that use different term IDs for the same pathway (e.g. Enrichr names) overlap less. Tests use only terms found by at least one compared run.</p>
        <p>Use the <em>Runs</em> filter to include or exclude runs, and <em>Found by all</em> to keep only consensus terms. <em>Arena3D ↗</em> opens the comparison in 3D, with one layer per run, a layer of genes, and links between the same term in different runs.</p>
      </>
    ),
  },
  {
    id: 'utilities',
    title: 'Quick actions',
    body: (
      <>
        <p>The <strong>Gene tools</strong> tab (and each list's <em>⋯</em> menu) holds tools that inspect or transform a list without running an enrichment. The first three share one lookup at MyGene.info, which recognises gene symbols, older and alternative names, Ensembl, Entrez and UniProt IDs.</p>
        <h3>Annotate a list</h3>
        <p>A table of every gene with its current symbol, full name, gene type (protein-coding, ncRNA, pseudogene…), chromosome position and band, and Ensembl and Entrez IDs, with links to GeneCards, Ensembl and NCBI. Search it, copy the symbols, or export it as Excel or TSV.</p>
        <h3>Check and clean a list</h3>
        <p>Counts the IDs that are recognised as given, those that are older or alternative names of a gene (e.g. <code>MLL</code>, now <code>KMT2A</code>), those not found, and those that point to the same gene as another ID. Choose what to fix — remove the IDs not found, replace old names with the current symbol (lists of gene symbols only), keep one ID per gene — and save the cleaned list. The original list is kept.</p>
        <h3>Filter a list</h3>
        <p>Keep genes by type (<em>Protein-coding only</em> is one click) and by chromosome, and optionally remove placeholder and antisense names such as <code>LOC…</code>, <code>LINC…</code>, <code>C1orf…</code> and <code>…-AS1</code>. Save what is left as a new list. Useful after fetching genes from ClinVar or a disease, which can include such entries. For a ranked list, the cleaned or filtered list is saved without the scores.</p>
        <h3>Convert IDs</h3>
        <p>Translates a list to another identifier type with g:Convert. <em>Best only</em> keeps one target per input; <em>All</em> keeps every mapping. Select rows and save them as a new list.</p>
        <h3>Find orthologs</h3>
        <p>Maps a list to the corresponding genes of another organism with g:Orth — useful for running mouse data through human-only resources.</p>
      </>
    ),
  },
  {
    id: 'regulators',
    title: 'Regulators, drugs and more',
    body: (
      <>
        <p>The <em>Regulators &amp; drugs</em> section of the workspace goes beyond term enrichment. Each analysis runs in the background with a progress bar; results are stored with your workspace and included when you save the session.</p>
        <h3>Transcription factors and kinases</h3>
        <p><strong>ChEA3</strong> (Keenan et al. 2019, <em>Nucleic Acids Res</em> 47:W212) ranks transcription factors whose targets — from ChIP-seq (ENCODE, ReMap, literature), co-expression (GTEx, ARCHS4) and co-occurrence — overlap your list. <strong>KEA3</strong> (Kuleshov et al. 2021, <em>Nucleic Acids Res</em> 49:W304) does the same for kinases from substrate, interaction and co-expression data. The <em>mean rank</em> integrates the evidence libraries: lower is stronger. Click or box-select bars to see the factors' target genes in your list, ranked, and save them as a list. Both use human symbols; map other organisms with <em>Find orthologs</em> first (for fly lists, use RcisTarget below). ChEA3, KEA3 and X2K take at most 3,000 genes. The result says how many were sent out of your list and names entries that are not gene symbols. Copy the left-out genes to run them as a second list.</p>
        <p>For <em>Drosophila melanogaster</em> lists, transcription factors are found with <strong>RcisTarget</strong> (Aibar et al. 2017, <em>Nat Methods</em> 14:1083), on the fly genes themselves, so nothing is lost to ortholog mapping. RcisTarget looks for DNA motifs over-represented near the genes of your list: each motif of the cisTarget dm6 database (v10, Aerts lab) ranks every fly gene by how strongly the motif is found near it, and a motif is enriched when your genes sit high in its ranking (normalised enrichment score, NES ≥ 3; higher is stronger). Each motif is linked to the transcription factors that bind it, directly or through orthology (shown by default), or only through a similar motif (lower confidence; tick <em>Include motif-similarity annotations</em> to add them). Factors are ranked by their best motif's NES, and the genes of your list behind those motifs are its likely targets. Gene symbols, FlyBase IDs (FBgn…) and CG numbers all work; renamed genes are matched through FlyBase synonyms. Every directly or orthology-linked factor is listed, and the first 100 of the motif-similarity ones; the toolbar says how many were found. The Excel download also lists the enriched motifs (the 200 strongest). The motif database (about 45 MB) is downloaded the first time it is used.</p>
        <p>For kinases you can choose <strong>X2K</strong> (eXpression2Kinases; Clarke et al. 2018, <em>Nucleic Acids Res</em> 46:W171) instead of KEA3. KEA3 asks which kinases have their substrates and partners in your list. X2K asks which kinases sit upstream of the transcription factors that control your list, in three steps: transcription factors whose targets are enriched in the list (ChEA), a protein-interaction network that connects them (Genes2Networks), and kinases whose substrates are enriched in that network (KEA). It suits expression signatures, such as the up-regulated genes of an experiment, because kinases rarely change at the RNA level. Kinases are ranked by P-value, and their substrates are proteins of the network rather than genes of your list. The result also shows the transcription factors of the first step and the network.</p>
        <p className="row wrap"><Example kind="tf">Transcription factors example</Example> <Example kind="tf-fly">Fly transcription factors example (RcisTarget)</Example> <Example kind="kinase">Kinases example</Example></p>
        <h3>Drugs and perturbations</h3>
        <p>Give up- and down-regulated genes (for example from a volcano plot). Flame compares them with LINCS L1000 consensus signatures (Subramanian et al. 2017, <em>Cell</em> 171:1437) of compounds or CRISPR knock-outs via Enrichr. <strong>Reverse</strong> = perturbations that push the genes the other way (up genes go down, down genes go up) — candidate treatments; <strong>mimic</strong> = perturbations that cause a similar response. Score = −log10 adjusted p of the up genes plus that of the down genes. These are hypotheses from cell lines, not treatment advice.</p>
        <p><Example kind="drugs">Drug signatures example</Example></p>
        <h3>Cell types</h3>
        <p>An ordinary enrichment run: in the New run panel press <em>Cell types</em> under <em>Where to look</em>. It tests your list against marker-gene collections: PanglaoDB, CellMarker 2024, Azimuth, Tabula Sapiens (Enrichr) and MSigDB C8 (clusterProfiler). Useful for lists from single-cell clusters or deconvolution.</p>
        <p><Example kind="celltypes">Cell types example (NK cells, PBMC 3k)</Example></p>
        <h3>Literature enrichment</h3>
        <p>An ordinary enrichment run: in the New run panel press <em>Literature</em> under <em>Where to look</em>. The sources are <strong>PubMed</strong> (STRING: articles whose text mentions several of your genes), <strong>GeneSigDB</strong> (gene signatures published in papers) and <strong>Rummagene</strong> (Clarke et al. 2024: about 640,000 gene sets mined from supplementary tables of PubMed Central articles), the last two through Enrichr. Each term links to the article on PubMed or PubMed Central, so the result reads as “papers that reported a gene set like yours”.</p>
        <p><Example kind="literature">Literature example</Example></p>
        <h3>Protein network and modules</h3>
        <p>Shows STRING interactions among the proteins of a list (up to 500). Edges are coloured by the strongest evidence type, or drawn thicker for higher confidence. Select proteins in the network and save them as a list; download the network as TSV, Excel or an image, or open it in STRING or in Arena3D (each evidence type becomes its own edge channel).</p>
        <p><strong>Find modules</strong> splits the network into modules with Louvain community detection, runs g:Profiler on each module and colours the network by module, so a long list becomes a few functional units. Each module card shows its top terms; click a module to select its proteins, see all of its enriched terms in a table and save it as a list. The Excel export includes the modules and every module's terms.</p>
        <p><Example kind="ppi">Protein network example</Example></p>
        <h3>Robustness check</h3>
        <p>Tests whether an enrichment is solid, using MSigDB gene sets locally: <strong>stability</strong> = share of 50 subsamples (80% of the genes) in which a term stays significant; <strong>random rate</strong> = share of 50 random lists of the same size in which it is significant; and the number of terms at several FDR thresholds. Few stable terms, or random lists that give almost as many terms as yours, mean the result should be treated with caution. The check uses the <strong>same background</strong> as the enrichment: that of the list's latest run, or the measured genes of the list when there is no run yet. You can choose another one; the result shows which was used.</p>
        <p><Example kind="robustness">Robustness example</Example></p>
        <h3>Pathway activity per sample</h3>
        <p>In <em>From expression data → Pathway activity</em>, every sample gets a score per pathway: <strong>ssGSEA</strong> (Barbie et al. 2009, rank-based), a <strong>combined z-score</strong> (Lee et al. 2008) or <strong>PROGENy</strong> (Schubert et al. 2018; 14 signalling pathways from footprint genes). The heatmap shows the most variable pathways, scaled per pathway.</p>
        <p><Example kind="activity">Pathway activity example (airway RNA-seq)</Example></p>
      </>
    ),
  },
  {
    id: 'gsea',
    title: 'Ranked lists (GSEA)',
    body: (
      <>
        <p>Over-representation analysis (ORA) asks whether a function is over-represented among a <em>cut-off</em> list of genes. Gene set enrichment analysis (GSEA) needs no cut-off: it takes <em>all</em> measured genes ranked by a score and asks whether the genes of a function sit unusually high or low in the ranking. It picks up coordinated, modest changes that a cut-off would miss.</p>
        <h3>Running GSEA</h3>
        <ol>
          <li>Add a ranked list: upload IDs with scores, or <em>Save whole table as ranked list</em> from a volcano plot. GWAS gene scores from a <Link to="/help/variants">variant analysis</Link> also work.</li>
          <li>In <strong>+ New run</strong>, switch to <em>Ranked list (GSEA)</em>. Only ranked lists and GSEA-capable tools (clusterProfiler, using fgsea) are offered.</li>
          <li>Choose gene sets from the Molecular Signatures Database (MSigDB), grouped as on its website: <strong>H</strong> Hallmark, <strong>C1</strong> positional, <strong>C2</strong> curated (chemical and genetic perturbations, Reactome, WikiPathways, current KEGG pathways (downloaded from KEGG) and KEGG MEDICUS, BioCarta, PID), <strong>C3</strong> transcription-factor and microRNA targets, <strong>C4</strong> computational cancer sets, <strong>C5</strong> GO and HPO, <strong>C6</strong> oncogenic, <strong>C7</strong> immunologic, <strong>C8</strong> cell types and <strong>C9</strong> computational perturbations. Hallmark, GO BP, Reactome and KEGG (current pathways from KEGG) are selected by default. To test <strong>your own signature</strong> (a published one, the genes of another experiment, cell-type markers), click <em>+ Paste a signature</em> under <em>Your own signatures</em> and paste its genes, or upload several as a GMT file: each becomes a separate GSEA run that is always reported, significant or not, with its enrichment plot. The background option is hidden: in GSEA the universe is the ranked list itself.</li>
        </ol>
        <h3>Reading GSEA results</h3>
        <dl className="details">
          <dt>NES</dt><dd>Normalised enrichment score. Positive = the set's genes are concentrated at the top of your ranking (e.g. up-regulated); negative = at the bottom. Its size is comparable across sets.</dd>
          <dt>P-value</dt><dd>Corrected for multiple testing with the method you chose (Benjamini–Hochberg by default).</dd>
          <dt>Genes found</dt><dd>The <em>leading edge</em>: the genes that account for the enrichment signal.</dd>
        </dl>
        <p>The <strong>GSEA enrichment plot</strong> tab draws the classic figure for each term (the selected terms, or the first ones of the table): the running enrichment score with its peak (the ES), a barcode of where the set's genes sit in your ranking, a red-to-blue band of the ranking and the ranked scores with their zero crossing, plus NES, adjusted p and the leading-edge genes. Each term is its own figure, ready to save as an image for a paper.</p>
        <p>GSEA runs open with NES on the x-axis of the dot plot and bar chart, and the table gains an NES column. Sets with fewer than 10 or more than 500 genes in your list are skipped, and the run reports how many.</p>
      </>
    ),
  },
  {
    id: 'variants',
    title: 'Variants and GWAS',
    body: (
      <>
        <p>For geneticists who start from variants rather than genes. Choose <strong>From variants or GWAS</strong> on the workspace's Input tab; analyses you have already run are listed under the input options.</p>
        <h3>Input</h3>
        <ul>
          <li><strong>Variant list</strong> — dbSNP rsIDs, VCF lines (CHROM POS ID REF ALT), <code>chr:pos:ref:alt</code> or HGVS notation, one per line. <Example kind="variants">Example</Example></li>
          <li><strong>GWAS summary statistics</strong> — a table with columns <code>SNP</code>, <code>CHR</code>, <code>BP</code> and <code>P</code> (tab, comma or space separated). <Example kind="gwas">Example</Example></li>
        </ul>
        <p>Up to 2,000 variants per analysis. Human and several model organisms are supported (the organisms Ensembl annotates). Annotation takes about 1–2 seconds per variant.</p>
        <h3>What Flame does</h3>
        <p>Each variant is annotated with the <a href="https://rest.ensembl.org/" target="_blank" rel="noopener noreferrer">Ensembl Variant Effect Predictor</a>: the most severe consequence, its impact (HIGH, MODERATE, LOW, MODIFIER), the affected genes, population frequency and ClinVar significance. Known associations with traits and diseases (GWAS Catalog, ClinVar, OMIM and others) are retrieved for rsIDs.</p>
        <h3>The report</h3>
        <ul>
          <li><strong>Summary cards</strong> and bar charts of impact, consequence, ClinVar significance and chromosome.</li>
          <li><strong>Manhattan plot</strong> (GWAS input) — −log10 p along the genome; the dotted red line marks genome-wide significance (5 × 10⁻⁸).</li>
          <li><strong>Variants → genes → traits</strong> Sankey diagram, the most frequent traits first.</li>
          <li><strong>Genome Circos</strong> — chromosomes around a circle with your variants in genomic order, outer bars for −log10 p (GWAS) or impact, and bundled links between variants associated with the same trait. Click a trait to focus on it.</li>
          <li><strong>Traits table</strong> — click a trait to filter the variants. <strong>Variants table</strong> — filter by impact, download as CSV. Click a variant or gene to open it in the Ensembl, UCSC or NCBI genome browsers, dbSNP, gnomAD, ClinVar, the GWAS Catalog or LitVar.</li>
          <li><strong>Arena3D ↗</strong> — the same three layers (variants coloured by impact, genes, traits) as a 3D network.</li>
        </ul>
        <h3>From variants to enrichment</h3>
        <p>In the <em>Genes</em> panel, save the affected genes as a list and run any enrichment tool on it. For GWAS input you can also save a <em>ranked list</em> (gene score = −log10 of its best variant p-value) and run <Link to="/help/gsea">GSEA</Link>, which uses all loci rather than only genome-wide significant ones.</p>
      </>
    ),
  },
  {
    id: 'display',
    title: 'Colours, undo and accessibility',
    body: (
      <>
        <h3>Chart palettes</h3>
        <p>Every visualization has its own palette menu (◐) in its toolbar — wherever there is a chart or network to colour: the plot views of results and comparisons (not their tables), the variant report, the protein network and the analysis results. Dialogs and pages without a visualization do not show it. The choice applies only to that visualization and is remembered for it in this browser, so one figure can be colour-blind safe or grayscale while the others keep their colours:</p>
        <ul>
          <li><strong>Flame</strong> — the default colours, matching the logo; annotation sources keep their usual colours.</li>
          <li><strong>Colour-blind safe</strong> — Okabe–Ito categories and the Cividis scale, distinguishable with all common colour-vision deficiencies.</li>
          <li><strong>Vivid</strong> — Tableau 10 and Plasma, high contrast for slides.</li>
          <li><strong>Pastel</strong> — soft colours for posters and backgrounds.</li>
          <li><strong>Grayscale (print)</strong> — shades of grey for black-and-white printing.</li>
          <li><strong>My colours</strong> — your own palette: pick up to 12 category colours (or paste hex codes, e.g. from ColorBrewer or a journal's style guide) and the low and high colours of continuous scales with <em>Edit colours</em>. It is kept in this browser and used by every visualization set to <em>My colours</em>.</li>
        </ul>
        <p>Continuous scales always run from light (weak) to dark (strong). Exported figures use the palette of that visualization. The ☾ button switches between light and dark themes.</p>
        <h3>Undo and redo</h3>
        <p>On result and comparison pages, ↶ and ↷ (or <kbd>Ctrl</kbd>/<kbd>⌘</kbd>+<kbd>Z</kbd>, <kbd>Shift</kbd>+<kbd>Ctrl</kbd>/<kbd>⌘</kbd>+<kbd>Z</kbd>, <kbd>Ctrl</kbd>+<kbd>Y</kbd>) step through changes to the view, filters, settings and selection. In the workspace, deleting or renaming a list, removing a run, or clearing all data shows an <em>Undo</em> button for a few seconds before it takes effect.</p>
        <h3>Selecting in charts</h3>
        <p>Charts that hold items you can select show a small switch: <strong>Box select</strong>, <strong>Lasso</strong>, <strong>Zoom</strong> and <strong>Pan</strong> (Plotly charts; the gene bar charts of the fetch dialogs are simply clicked), or <strong>Click / drag</strong>, <strong>Box select</strong> and <strong>Lasso</strong> (networks, Circos and hive plots). Hold Shift to add to the selection. Selections feed the <em>Selected</em> panel (results and comparisons), the variants table (variant reports) or a <em>Save as list</em> box (inputs and the protein network).</p>
        <h3>Keyboard and screen readers</h3>
        <p>All controls can be reached with the keyboard; <em>Skip to content</em> appears on the first Tab. Charts have text alternatives, and every chart's data can be downloaded as a table.</p>
      </>
    ),
  },
  {
    id: 'session',
    title: 'Sessions: save, load and status',
    body: (
      <>
        <p>Your workspace link is the only key to your data — keep it to yourself unless you want to share results. <em>QR code</em>, next to the link (in the <em>Bookmark this link</em> bar and in the Session dialog), shows the link as a QR code to scan with a phone or tablet, and downloads it as PNG or SVG, e.g. for a poster or slide. The code is made in your browser; the link is not sent anywhere. Anyone who scans it gets the same access as with the link. A workspace is deleted after <RetentionDays /> days without use; every visit restarts the clock.</p>
        <h3>Status</h3>
        <p>The bar under the workspace link shows whether everything is in your last session file (<em>Saved</em>), whether you changed anything since (<em>Changes since last save</em>) or never saved (<em>Not saved to a file</em>), how many jobs are still running, and until when the workspace is kept. The <em>Status</em> tab of the Session dialog adds counts of lists, runs, analyses and gene sets, and the amount of stored data.</p>
        <h3>Save</h3>
        <p><em>Save</em> (or <kbd>Ctrl</kbd>/<kbd>⌘</kbd>+<kbd>S</kbd>) downloads a session file. Choose what to include — gene lists (with scores for ranked lists), custom gene sets, finished enrichment results (all or selected runs), variant and GWAS analyses, and your display settings (theme, the palette of each view, chart colours and text, network style, visible tabs) — the file name, and whether to compress it (.json.gz, usually 5–10× smaller). Running jobs are not saved.</p>
        <h3>Load</h3>
        <p><em>Load</em> accepts .json and .json.gz session files (choose or drop the file). Flame shows what the file contains and when it was saved; pick the parts to load and where: <strong>add</strong> to this workspace, <strong>replace</strong> its contents (undoable for a few seconds), or open it in a <strong>new workspace</strong>. Session files hold plain data only and are checked on loading; anything that cannot be read is skipped and reported. Files up to 25 MB can be loaded.</p>
        <h3>Clear or delete</h3>
        <p>Clear all data (undoable for a few seconds) or delete the workspace and its link permanently. See the <Link to="/privacy">privacy page</Link> for details.</p>
      </>
    ),
  },
  {
    id: 'faq',
    title: 'FAQ',
    body: (
      <dl className="faq">
        <dt>A run finished with no significant terms. Why?</dt><dd>The list may be small or functionally diverse, the IDs may not match the organism, or the chosen sources may not cover your genes. Check <em>Run details</em> for unmapped IDs, add sources, or try another tool.</dd>
        <dt>Why do tools give different results?</dt><dd>They use different database versions, statistics and backgrounds. Comparing runs shows where they agree. Agreement describes the results and does not confirm a term: the tools share annotation databases, so they can be wrong together, above all against the whole genome (see Background).</dd>
        <dt>Fold enrichment is missing.</dt><dd>Some tools do not report the background size needed to compute it. Provide a custom background list, or use gene ratio instead.</dd>
        <dt>I have SNPs or GWAS results, not genes.</dt><dd>Use <Link to="/help/variants">Variants and GWAS</Link>: it annotates the variants, finds the genes and traits they affect, and turns them into a gene list or ranked list for enrichment.</dd>
        <dt>I work with microRNAs. What can Flame do?</dt><dd>Two things. <strong>Starting from microRNAs</strong> (e.g. those changed in your experiment): choose <em>From microRNAs</em> on the Input tab, paste them, and Flame finds their experimentally supported (TarBase and miRTarBase, via miREvidence) or predicted (miRDB) target genes; keep the genes hit by several of your microRNAs and run enrichment on them. <strong>Starting from genes</strong>: run a gene list (or a ranked list with GSEA) against the microRNA sources — miRTarBase in g:Profiler, miRNA annotations in GeneCodis, and MSigDB miRDB target sets in clusterProfiler — to see which microRNAs may regulate it. <Example kind="mirna">Open the microRNA example</Example></dd>
        <dt>Should I use ORA or GSEA?</dt><dd>Use ORA when you have a clear list of genes (e.g. significant hits). Use GSEA when you have scores for all measured genes; it needs no cut-off and detects subtle, coordinated shifts. See <Link to="/help/gsea">Ranked lists (GSEA)</Link>.</dd>
        <dt>Are the figures colour-blind friendly?</dt><dd>Choose <em>Colour-blind safe</em> in the ◐ palette menu of the figure; see <Link to="/help/display">Colours, undo and accessibility</Link>.</dd>
        <dt>Can I analyse metabolites or lipids?</dt><dd>Not yet — Flame currently analyses genes and proteins.</dd>
        <dt>How do I cite Flame?</dt><dd>See <Link to="/cite">How to cite</Link>.</dd>
        <dt>Can I use Flame from scripts?</dt><dd>Yes — see the <Link to="/api-docs">API page</Link> and the Python example.</dd>
      </dl>
    ),
  },
]

export default function HelpPage() {
  const { topic } = useParams()
  const current = TOPICS.find((t) => t.id === topic) ?? TOPICS[0]
  return (
    <div className="doc-layout">
      <nav className="doc-nav" aria-label="Help topics">
        <h2>Help</h2>
        {TOPICS.map((t) => <NavLink key={t.id} to={`/help/${t.id}`} className={() => (t.id === current.id ? 'active' : '')}>{t.title}</NavLink>)}
      </nav>
      <article className="doc">
        <h1>{current.title}</h1>
        {current.body}
      </article>
    </div>
  )
}
