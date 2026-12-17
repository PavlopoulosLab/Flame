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
    : `Whole genome (tool default)${d?.backgroundSize ? ` · ${d.backgroundSize.toLocaleString()} genes` : ''}`
  // A custom-set GSEA reports every set (threshold 1): say so instead of "p < 1".
  const sig = gsea && Number(p.threshold) >= 1 ? `${metricShort(p.metric)}, all sets reported` : `${metricShort(p.metric)} < ${p.threshold}`
  const rows: (ParamRow | null)[] = [
    ['Analysis', gsea ? 'Gene set enrichment (GSEA)' : 'Over-representation (ORA)'],
    ['Tool', p.customSourceId ? `Your gene sets (${gsea ? 'clusterProfiler GSEA' : 'hypergeometric test'})` : toolLabel],
    [gsea ? 'Ranked list' : 'Input list', listValue],
    ['Organism', run.organismName.replace(/ \[NCBI.*$/, '')],
    gsea
      ? ['Ranked genes', p.rankedGenes ? `${p.rankedGenes.toLocaleString()}${p.scoreType ? `, ${SCORE_TYPES[p.scoreType] ?? p.scoreType}` : ''}` : '']
      : ['Background', bgValue],
    [sources.length === 1 ? 'Source' : 'Sources', sources.join(', ')],
    ['Significance', sig],
    gsea && p.minSetSize && p.maxSetSize ? ['Gene-set size', `${p.minSetSize.toLocaleString()}–${p.maxSetSize.toLocaleString()} genes`] : null,
    ['Significant terms', run.resultCount != null ? run.resultCount.toLocaleString() : ''],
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
