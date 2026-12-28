import { describe, expect, it, vi } from 'vitest'
import type { AnalyteList, Run, RunDetails } from '../../api/types'

// Plotly needs a browser; the rows under test do not draw anything.
vi.mock('../../components/charts', () => ({ Plot: () => null, NetworkGraph: () => null }))

const { defaultBackground, runParamRows } = await import('./RunParameters')
const { taskParamRows } = await import('../analyses/Analyses')
const { paramsText, shownRows } = await import('../../components/ParamsBox')

const run = (over: Partial<Run> = {}, params: Record<string, unknown> = {}): Run => ({
  id: 'r1', tool: 'gProfiler', toolKey: 'gprofiler', displayNumber: 1, paradigm: 'ORA', title: 'g:Profiler (1)', listId: 'l1', listName: 'My genes',
  backgroundList: null, organismTaxId: 9606, organismName: 'Homo sapiens (Human) [NCBI Tax. ID: 9606]', status: 'complete', error: null,
  resultCount: 321, messages: [], created: 1_765_000_000, finished: 1_765_000_060,
  params: { geneListName: 'My genes', datasources: ['GO:BP', 'KEGG'], threshold: 0.05, namespace: 'USERINPUT', metric: 'gSCS', backgroundMode: 'genome', ...params } as Run['params'],
  ...over,
})
const get = (rows: [string, unknown, string?][], label: string) => rows.find((r) => r[0] === label)?.[1]

describe('run parameters box', () => {
  it('ORA: tool, list with mapped IDs, organism without the NCBI suffix, genome background, sources and cut-off', () => {
    const d = { inputSize: 200, mappedCount: 198, backgroundSize: 20000 } as RunDetails
    const rows = runParamRows(run(), d, 'g:Profiler')
    expect(get(rows, 'Analysis')).toBe('Over-representation (ORA)')
    expect(get(rows, 'Tool')).toBe('g:Profiler')
    expect(get(rows, 'Input list')).toBe('My genes · 200 IDs (198 mapped)')
    expect(get(rows, 'Organism')).toBe('Homo sapiens (Human)')
    expect(get(rows, 'Background')).toBe('Whole genome (tool default) · 20,000 genes')
    expect(get(rows, 'Sources')).toBe('GO:BP, KEGG')
    expect(get(rows, 'Significance')).toBe('g:SCS < 0.05')
    expect(get(rows, 'Significant terms')).toBe('321')
    expect(get(rows, 'Gene-set size')).toBeUndefined()
  })

  it('ORA with a custom background names the list and its size', () => {
    const rows = runParamRows(run({ backgroundList: 'measured genes' }, { backgroundMode: 'custom', backgroundList: 'measured genes', metric: 'fdr' }),
      { backgroundSize: 12426 } as RunDetails, 'g:Profiler')
    expect(get(rows, 'Background')).toBe('measured genes · 12,426 genes')
    expect(get(rows, 'Significance')).toBe('FDR (BH) < 0.05')
  })

  it('GSEA: ranked genes with the score type and gene-set sizes instead of a background', () => {
    const rows = runParamRows(run({ paradigm: 'GSEA' }, { paradigm: 'GSEA', metric: 'BH', datasources: 'HALLMARK', rankedGenes: 17139, scoreType: 'std', minSetSize: 10, maxSetSize: 500 }),
      undefined, 'clusterProfiler')
    expect(get(rows, 'Analysis')).toBe('Gene set enrichment (GSEA)')
    expect(get(rows, 'Ranked list')).toBe('My genes')
    expect(get(rows, 'Ranked genes')).toBe('17,139, positive and negative scores')
    expect(get(rows, 'Background')).toBeUndefined()
    expect(get(rows, 'Source')).toBe('HALLMARK')
    expect(get(rows, 'Gene-set size')).toBe('10–500 genes')
  })

  it('custom gene sets in GSEA report every set (threshold 1)', () => {
    const rows = runParamRows(run({ paradigm: 'GSEA', tool: 'Custom: motifs' }, { paradigm: 'GSEA', metric: 'BH', threshold: 1, customSourceId: 'x', datasources: 'motifs' }),
      undefined, 'Custom: motifs')
    expect(get(rows, 'Tool')).toBe('Your gene sets (clusterProfiler GSEA)')
    expect(get(rows, 'Significance')).toBe('FDR (BH), all sets reported')
    expect(get(rows, 'Gene sets reported')).toBe('321')
    expect(defaultBackground(run({ paradigm: 'GSEA', tool: 'Custom: motifs' }))).toBe('Not used (GSEA tests all ranked genes)')
    expect(get(rows, 'Significant terms')).toBeUndefined()
  })

  it('own gene sets without a background: the universe is the genes of the file, not the genome', () => {
    // As a finished run comes back from the server: its parameters no longer hold customSourceId.
    const own = run({ tool: 'Custom: motifs', toolKey: 'custom: motifs' }, { metric: 'BH', datasources: ['motifs'] })
    const rows = runParamRows(own, { backgroundSize: 4384 } as RunDetails, 'Custom: motifs')
    expect(get(rows, 'Tool')).toBe('Your gene sets (hypergeometric test)')
    expect(get(rows, 'Background')).toBe('All genes in the gene-set file · 4,384 genes')
    expect(get(rows, 'Significant terms')).toBe('321')
    const bg = run({ tool: 'Custom: motifs', backgroundList: 'measured' }, { metric: 'BH', backgroundMode: 'custom' })
    expect(get(runParamRows(bg, undefined, ''), 'Background')).toBe('measured')
  })

  it('copies as one "Label: value" line per shown row', () => {
    const rows = shownRows([['Tool', 'g:Profiler'], null, ['Empty', ''], ['Sources', 'GO:BP, KEGG']])
    expect(paramsText(rows)).toBe('Tool: g:Profiler\nSources: GO:BP, KEGG')
  })
})

describe('analysis parameters box', () => {
  const list = { id: 'l1', name: 'Dex up', size: 200, organismTaxId: 9606 } as AnalyteList
  const org = (t: number) => (t === 9606 ? 'Homo sapiens (Human)' : String(t))

  it('modules: STRING network type, score level, module size and enrichment sources from the result', () => {
    const rows = taskParamRows('modules', { score: 700, networkType: 'physical', minSize: 4, sources: ['GO:BP', 'KEGG'], nodes: 150, edges: 900 }, {}, 'STRING', list, undefined, undefined, org)
    expect(get(rows, 'Input list')).toBe('Dex up · 200 IDs')
    expect(get(rows, 'Network')).toBe('STRING physical network')
    expect(get(rows, 'Interaction score')).toBe('High (≥ 0.700)')
    expect(get(rows, 'Modules')).toBe('Louvain communities of ≥ 4 proteins')
    expect(get(rows, 'Module enrichment')).toBe('g:Profiler GO:BP, KEGG (FDR < 0.05)')
    expect(get(rows, 'Network size')).toBe('150 proteins, 900 links')
  })

  it('drugs: both lists by name, signature type and library', () => {
    const rows = taskParamRows('drugs', { kind: 'crispr', upCount: 200, downCount: 0, library: 'LINCS L1000 CRISPR' }, { upList: 'Dex up', downList: null }, 'LINCS L1000', undefined, 'x', undefined, org)
    expect(get(rows, 'Up-regulated')).toBe('Dex up · 200 genes')
    expect(get(rows, 'Down-regulated')).toBe('none')
    expect(get(rows, 'Signatures')).toBe('CRISPR knock-outs')
  })

  it('robustness: sources, test, subsamples and random lists', () => {
    const rows = taskParamRows('robustness', { nBoot: 50, nRandom: 50, fraction: 0.8, fdr: 0.05, universe: 18000 }, { sources: ['GO:BP', 'REAC'] }, 'MSigDB', list, undefined, 1_765_000_000, org)
    expect(get(rows, 'Sources')).toBe('MSigDB GO:BP, REAC')
    expect(get(rows, 'Subsamples')).toBe('50 × 80% of the genes')
    expect(get(rows, 'Random lists')).toBe('50 of the same size')
    expect(get(rows, 'Background')).toBe('Whole genome (all genes of these sets)')
    const own = taskParamRows('robustness', { universe: 11000, backgroundMode: 'custom', backgroundList: 'Measured genes: RNA-seq', backgroundSize: 12426 },
      { sources: ['GO:BP'], backgroundOrigin: 'run', backgroundRun: 'g:Profiler (1)' }, 'MSigDB', list, undefined, undefined, org)
    expect(get(own, 'Background')).toBe('Measured genes: RNA-seq · 12,426 genes (as in g:Profiler (1))')
    expect(get(rows, 'Started')).toBeTruthy()
  })

  it('TF / kinase: genes sent and libraries; a deleted list falls back to the title', () => {
    const rows = taskParamRows('tf', { queried: 3000, total: 3500, libraries: ['ENCODE', 'ReMap'] }, {}, 'ChEA3', undefined, 'Transcription factors of Old list', undefined, org)
    expect(get(rows, 'Title')).toBe('Transcription factors of Old list')
    expect(get(rows, 'Genes sent')).toBe('3,000 of 3,500')
    expect(get(rows, 'Libraries (2)')).toBe('ENCODE; ReMap')
  })
})
