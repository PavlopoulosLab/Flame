import { useQuery } from '@tanstack/react-query'
import { api, getWorkspaceId } from '../../api/client'
import { useConfig } from '../../api/hooks'
import type { Run, RunDetails } from '../../api/types'
import { count, ParamsBox, type ParamRow } from '../../components/ParamsBox'

/** Short names of the corrections tools report (the run stores the tool's own code). */
const METRIC_SHORT: Record<string, string> = {
  gSCS: 'g:SCS', fdr: 'FDR (BH)', FDR: 'FDR', BH: 'FDR (BH)', BY: 'FDR (BY)', adjusted_pvalue: 'FDR (BH)',
  bonferroni: 'Bonferroni', BONFERRONI: 'Bonferroni', holm: 'Holm', hochberg: 'Hochberg', hommel: 'Hommel',
  none: 'Uncorrected p', NONE: 'Uncorrected p', p_value: 'Uncorrected p', top: 'Top 100 terms',
}
export const metricShort = (m: string | undefined) => (m ? METRIC_SHORT[m] ?? m : '')

const SCORE_TYPES: Record<string, string> = { std: 'positive and negative scores', pos: 'positive scores only', neg: 'negative scores only' }

type ExtraParams = { paradigm?: string; rankedGenes?: number; scoreType?: string; minSetSize?: number; maxSetSize?: number; customSourceId?: string }

/** A run on the user's own gene sets. (The tool name also tells it for finished runs, whose parameters lack the set's ID.) */
const ownGeneSets = (run: Run) => !!(run.params as ExtraParams | undefined)?.customSourceId || run.tool.startsWith('Custom: ')
/** GSEA on own gene sets reports every set it tested (threshold 1), significant or not. */
export const reportsAllSets = (run: Run) => (run.paradigm === 'GSEA' || (run.params as ExtraParams).paradigm === 'GSEA') && Number(run.params.threshold) >= 1
/** What the result count of a run counts. */
export const resultCountLabel = (run: Run) => (reportsAllSets(run) ? 'Gene sets reported' : 'Significant terms')
/** The significance cut-off of a run, in words. */
export const significanceText = (run: Run) => (reportsAllSets(run) ? `${metricShort(run.params.metric)}, all sets reported` : `${metricShort(run.params.metric)} < ${run.params.threshold}`)
/** The universe of a run without a background list. GSEA has none: it tests the ranked genes themselves. */
export const defaultBackground = (run: Run) => (run.paradigm === 'GSEA' ? 'Not used (GSEA tests all ranked genes)'
  : ownGeneSets(run) ? 'All genes in the gene-set file' : 'Whole genome (tool default)')

const when = (s: number | null | undefined) => (s ? new Date(s * 1000).toLocaleString(undefined, { dateStyle: 'medium', timeStyle: 'short' }) : '')

/** The rows of a run's parameters box (exported for tests). */
export function runParamRows(run: Run, d: RunDetails | undefined, toolLabel: string): ParamRow[] {
  const p = run.params as Run['params'] & ExtraParams
  const gsea = run.paradigm === 'GSEA' || p.paradigm === 'GSEA'
  const sources = [p.datasources ?? []].flat().filter(Boolean)
  const inputSize = d?.inputSize
  const listValue = inputSize != null
    ? `${run.listName} · ${count(inputSize, 'ID')}${d?.mappedCount != null && d.mappedCount !== inputSize ? ` (${d.mappedCount.toLocaleString()} mapped)` : ''}`
    : run.listName
  const custom = p.backgroundMode === 'custom' && (p.backgroundList ?? run.backgroundList)
  const bgValue = custom
    ? `${p.backgroundList ?? run.backgroundList}${d?.backgroundSize ? ` · ${d.backgroundSize.toLocaleString()} genes` : ''}`
    : `${defaultBackground(run)}${d?.backgroundSize ? ` · ${d.backgroundSize.toLocaleString()} genes` : ''}`
  const rows: (ParamRow | null)[] = [
    ['Analysis', gsea ? 'Gene set enrichment (GSEA)' : 'Over-representation (ORA)'],
    ['Tool', ownGeneSets(run) ? `Your gene sets (${gsea ? 'clusterProfiler GSEA' : 'hypergeometric test'})` : toolLabel],
    [gsea ? 'Ranked list' : 'Input list', listValue],
    ['Organism', run.organismName.replace(/ \[NCBI.*$/, '')],
    gsea
      ? ['Ranked genes', p.rankedGenes ? `${p.rankedGenes.toLocaleString()}${p.scoreType ? `, ${SCORE_TYPES[p.scoreType] ?? p.scoreType}` : ''}` : '']
      : ['Background', bgValue],
    [sources.length === 1 ? 'Source' : 'Sources', sources.join(', ')],
    ['Significance', significanceText(run)],
    gsea && p.minSetSize && p.maxSetSize ? ['Gene-set size', `${p.minSetSize.toLocaleString()}–${p.maxSetSize.toLocaleString()} genes`] : null,
    [resultCountLabel(run), run.resultCount != null ? run.resultCount.toLocaleString() : ''],
    ['Run on', when(run.finished ?? run.created)],
  ]
  return rows.filter((r): r is ParamRow => !!r)
}

/** Left-hand box of a results page: the parameters this run was made with. */
export function RunParameters({ run, onMore }: { run: Run; onMore: () => void }) {
  const { data: config } = useConfig()
  // The same query as Run details, so opening that window needs no second request.
  const q = useQuery({ queryKey: ['details', getWorkspaceId(), run.id], queryFn: () => api<RunDetails>(`/runs/${encodeURIComponent(run.id)}/details`) })
  const toolLabel = config?.tools.find((t) => t.id === run.tool || t.key === run.toolKey)?.name ?? run.tool
  return (
    <ParamsBox rows={runParamRows(run, q.data, toolLabel)}
      actions={<button type="button" className="btn btn-ghost btn-sm" onClick={onMore}>All details…</button>} />
  )
}
