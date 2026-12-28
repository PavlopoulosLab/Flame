// Shapes returned by the Flame REST API (api/routes/*.R)

export interface ToolConfig {
  key: string
  id: string
  label: string
  name: string
  paradigms: string[]
  datasources: string[]
  metrics: { label: string; value: string }[]
  defaultMetricGenome: string
  defaultMetricBackground: string
  supportsBackground: boolean
  organismCount: number
  /** Longest list the tool takes (PANTHER); larger lists are not sent to it. */
  maxIds?: number | null
  color: string
}

export interface OrganismOption {
  value: string
  label: string
  searchText?: string
  shortName?: string
}

export interface IdFormat {
  value: string
  label: string
  example?: string
  group?: string
  common?: boolean
}

export interface ResultTabConfig {
  tabId: string
  label: string
  icon: string
  defaultVisible: boolean
  hasArena3D: boolean
  tabType: string
}

export interface AppConfig {
  version: string
  tools: ToolConfig[]
  datasourceCategories: { category: string; sources: { label: string; id: string }[] }[]
  defaultDatasources: string[]
  /** GSEA gene sets: MSigDB as its website organises it (H, C1–C9), with set counts. */
  gseaDefaultDatasources: string[]
  msigdbCollections: { code: string; name: string; text: string; sources: { id: string; label: string; sets?: number }[] }[]
  datasourceColors: Record<string, string>
  linkProviders: Record<string, string>
  geneNodeColor: string
  idFormats: IdFormat[]
  commonOrganisms: OrganismOption[]
  analytes: { analyteType: string; key: string; label: string; uploadEnabled: boolean }[]
  resultTabs: ResultTabConfig[]
  networkLayouts: string[]
  customSourceTool: { key: string; label: string; metrics: { label: string; value: string }[] }
  limits: { maxLists: number; maxIdsPerList: number; maxRankedIds?: number; maxTextBytes: number; retentionDays: number; stringMaxIds: number }
  emailNotifications: boolean
}

export interface AnalyteList {
  id: string
  name: string
  analyteType: string
  organismTaxId: number
  organismName: string
  idFormat: string
  ranked?: boolean
  size: number
  created: number
  meta: Record<string, unknown>
  ids?: string[]
}

export type RunStatus = 'queued' | 'running' | 'complete' | 'error'

export interface RunParams {
  geneListName: string
  datasources: string[] | string
  threshold: number
  namespace: string
  metric: string
  backgroundMode: 'genome' | 'custom'
  backgroundList?: string | null
}

export interface Run {
  id: string
  tool: string
  toolKey: string
  displayNumber: number
  paradigm: string
  /** The title shown: the user's own (name) or the automatic one (autoTitle). */
  title: string
  autoTitle?: string
  name?: string | null
  listId: string
  listName: string
  backgroundList: string | null
  organismTaxId: number
  organismName: string
  params: RunParams
  status: RunStatus
  error: string | null
  resultCount: number | null
  messages: string[]
  created: number
  finished: number | null
  /** Latest progress report of a queued or running job. */
  progress?: { fraction: number; message: string; elapsed: number } | null
}

export interface CustomSource {
  id: string
  name: string
  termCount?: number
  term_count?: number
  created: number
}

export interface WorkspaceSummary {
  id: string
  created: number
  expires: number
  hasEmail: boolean
  lists: AnalyteList[]
  runs: Run[]
  sources: CustomSource[]
  /** How many variant annotations and analyses (running ones too) the workspace holds. Absent from older servers. */
  variantCount?: number
  analysisCount?: number
}

export interface Term {
  id: string
  source: string
  name: string
  pvalue: number
  log10p: number
  termSize: number
  querySize: number
  intersection: number
  geneRatio: number
  coverage: number
  foldEnrichment: number | null
  genes: string
  link: string | null
  nes?: number | null
  /** With redundancy reduction: how many terms this one stands for (itself included) and the merged ones as "name (ID) | …". */
  represents?: number
  merged?: string
  /** Client-side only: the term comes from the up- or down-regulated list of a volcano pair (mirrored plots). */
  direction?: 'up' | 'down'
  /** Client-side only: section of the up & down figure (a shared term is listed once per direction). */
  section?: 'up' | 'down' | 'shared'
}

export interface NetworkNode {
  id: string
  label: string
  kind: 'term' | 'gene'
  group: string
  name: string
  x: number
  y: number
}

export interface NetworkEdge {
  id: number
  from: string
  to: string
  weight: number
  width: number
  common?: number
  total?: number
}

export interface ViewData {
  view: string
  totalCount: number
  filteredCount: number
  shownCount: number
  availableSources: string[]
  /** Set when redundancy reduction is on: terms before and after, the method and cut-off used, and how many
   *  terms the method leaves as they are (non-GO terms for the semantic methods). */
  reduction?: { before: number; after: number; cutoff: number; method?: ReduceMethod; measure?: string; untouched?: number } | null
  terms: Term[]
  cells?: Record<string, string | number>[]
  network?: { nodes: NetworkNode[]; edges: NetworkEdge[]; layout: string }
  /** The ranking used: significance ('-log10Pvalue') when the chosen metric is missing on every term. */
  sortBy?: string
  /** Set when a term-term or gene-gene view shows fewer terms than asked: the most it draws. */
  topCap?: number | null
}

/** GET /runs/{id}/gene-scores: each gene of the run's terms with its input ID, and its position and score
 *  in the run's own list (null when not found). */
export interface GeneScores {
  ranked: boolean
  /** The list was edited after the run. */
  listChanged: boolean
  genes: { gene: string; input: string; position?: number | null; score?: number | null }[]
}

export type ReduceMethod = 'genes' | 'semantic' | 'revigo'

export interface ResultFilters {
  sources?: string[]
  /** Keep one representative term per group of overlapping terms. */
  reduce?: boolean
  /** How similarity is judged: shared genes (every source), GO semantic similarity (Wang, as clusterProfiler's
   *  simplify) or the REVIGO web service. */
  reduceMethod?: ReduceMethod
  /** Similarity at or above which two terms are merged: share of genes (0.2–0.9), Wang similarity (0.4–0.95),
   *  or REVIGO's allowed similarity (0.4, 0.5, 0.7 or 0.9). */
  reduceCutoff?: number
  /** REVIGO's semantic measure. */
  reduceMeasure?: 'SIMREL' | 'LIN' | 'RESNIK' | 'JIANG'
  search?: string
  pvalueMax?: number | null
  termSizeMin?: number | null
  termSizeMax?: number | null
  intersectionMin?: number | null
  intersectionMax?: number | null
  termCoverageMin?: number | null
  termCoverageMax?: number | null
}

export interface RunDetails extends Run {
  details: Record<string, unknown> | null
  backgroundSize?: number | null
  sourcesWithHits?: string[]
  inputSize?: number
  mappedCount?: number
  unmapped?: string[]
  noHitAnalytes?: string[]
  significantTerms?: number
}

export interface ComparisonTerm {
  id: string
  runIds: string[]
  source: string
  name: string
  tools: string
  rank: number
  combPvalue: number
  chisq: number
  termSize: number
  intersectionHits: string
  unionHits: string
  intersectionCount: number
  unionCount: number
  foldEnrichment?: number
  agreement?: number
  /** The active runs that searched the term's annotation source, and how many they are (agreement is out of these). */
  searchedBy?: string[]
  eligible?: number
  activeCombPvalue?: number
  negLog10p?: number
  /** "top" view: Robust Rank Aggregation score (lower = stronger consensus). */
  consensusScore?: number
  /** "top" view: mean / best normalised rank over the active runs (0 = top, 1 = not reported). */
  meanRank?: number
  bestRank?: number
  /** "top" view with collapsing: how many terms this row stands for, and the absorbed ones. */
  represents?: number
  merged?: string
  /** "top" view: the term in each active run (absent when the run did not report it). */
  cells?: Record<string, ComparisonCell | null | Record<string, never>>
}

export interface ComparisonCell { p: number; negLog10p?: number; rank: number; normRank: number; genes: number; geneRatio?: number }

export interface TopTermsPanel { source?: string | null; minAgreement?: number; eligibleCount?: number; collapsed?: number; shownCount?: number; rankedTerms?: number; terms: ComparisonTerm[] }

export interface ComparisonRunMeta {
  id: string
  tool: string
  displayNumber: number
  /** The run's own title (made unique in the comparison), or "Tool (n)". */
  label: string
  /** True when the label is the user's own title. */
  custom?: boolean
  /** The run's name as an Arena3D node or NORMA group: the label kept to letters, digits and ()_.-, or "Tool (n)". */
  exportLabel?: string
  paradigm: string
  organism: string
  listName: string
  datasources: string[]
  threshold: number
  metric: string
  inputSize?: number
  mappedSize?: number
  /** Name of the background list, or "genome". */
  background?: string
}

export interface OverviewChart {
  runs: {
    runId: string
    tool: string
    paradigm: string
    configGroup: number
    inputList: string
    runLabel: string
    opacity: number
    termsFound: number
    exclusiveTerms: number
    consensusBlocker: number
  }[]
  pins: { uniqueTerms: number; consensus: number; singleRun: number }
  metricLabels: Record<string, string>
  metricDescriptions: Record<string, string>
  pinLabels: Record<string, string>
}

export interface ComparisonData {
  view: 'overview' | 'bubble' | 'heatmap' | 'top'
  totalCount: number
  filteredCount: number
  shownCount?: number
  availableSources: string[]
  runs: ComparisonRunMeta[]
  activeRunIds: string[]
  terms: ComparisonTerm[]
  chart?: OverviewChart
  cells?: { term: string; run: string; value: number | null }[]
  /** "top" view */
  minAgreement?: number
  /** True: terms found by a majority of the runs that searched their source (at least two), instead of a fixed number. */
  majority?: boolean
  eligibleCount?: number
  collapsed?: number
  rankedTerms?: number
  sortBy?: string
  panels?: TopTermsPanel[]
}

export interface ComparisonFilters {
  runs?: string[]
  runsMode?: 'any' | 'all'
  consensusMin?: number | null
  consensusMax?: number | null
  sources?: string[]
  search?: string
  pvalueMax?: number | null
  termSizeMin?: number | null
  termSizeMax?: number | null
}

/** One term of a GSEA enrichment plot: running enrichment score, hits and leading edge. */
export interface GseaPlotTerm {
  id: string; name: string; source: string; nes: number; es: number; padj: number; setSize: number
  x: number[]; y: number[]; hits: number[]; hitGenes: string[]; peak: number; leadingEdge: string[]
}
export interface GseaPlotData {
  n: number; scoreType: string; metric: { x: number[]; y: number[] }; zeroCross: number | null; terms: GseaPlotTerm[]
}
