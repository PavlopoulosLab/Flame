import { useQuery, useQueryClient } from '@tanstack/react-query'
import { api, getWorkspaceId } from '../../api/client'
import type { JobProgress } from '../../components/Progress'
import { activeJobsDelay } from '../../lib/poll'

export type TaskType = 'tf' | 'kinase' | 'drugs' | 'modules' | 'robustness' | 'metabolites'

export interface TaskSummary {
  /** label: the title shown, the user's own (name) or the automatic one (autoLabel). */
  id: string; type: TaskType; label: string; autoLabel?: string; name?: string | null; status: 'running' | 'complete' | 'error'; error?: string | null
  progress?: JobProgress | null; started: number; runId?: string | null; listId?: string
  /** Settings it was started with (e.g. { method: 'x2k' } for kinases through X2K). */
  meta?: { method?: string } & Record<string, unknown>
}
/** The tool an analysis used: X2K for kinase analyses started with method x2k, else the type's own tool. */
export const taskTool = (t: Pick<TaskSummary, 'type' | 'meta'>) =>
  t.type === 'kinase' && t.meta?.method === 'x2k' ? 'X2K' : t.type === 'tf' && t.meta?.method === 'rcistarget' ? 'RcisTarget' : TASK_INFO[t.type]?.tool
export interface TaskState<T = unknown> {
  id: string; type: TaskType; status: TaskSummary['status']; error?: string | null; progress?: JobProgress | null
  result?: T | null; runId?: string | null; meta?: TaskSummary['meta']
}

export const startTask = (body: Record<string, unknown>) => api<{ id: string; type: TaskType; label: string }>('/analyses', { body })

/** All background analyses of this workspace (kept for a few hours). */
export function useTasks() {
  const ws = getWorkspaceId()
  return useQuery({
    queryKey: ['tasks', ws],
    queryFn: () => api<TaskSummary[]>('/analyses'),
    refetchInterval: (q) => activeJobsDelay(`tasks:${ws}`, q.state.data ?? []),
  })
}

/** Poll while the analysis runs: every 1.2 s at first, less often as it runs longer (lib/poll; `key` names the
 *  analysis). Stop on a 404 (the analysis was removed), as the modal then shows it. Other errors (server
 *  restarting, network blip) keep polling, so the view recovers on its own. */
export const taskPollInterval = (s: { status: string; error?: unknown; data?: { status: string } }, key?: string) =>
  ((s.error as { status?: number } | null | undefined)?.status === 404 ? false
    : !s.data ? 1200
    : s.data.status === 'running' ? (key ? activeJobsDelay('task', [{ id: key, status: 'running' }]) : 1200) : false)

/** One analysis, polled until it finishes. */
export function useTask<T>(id: string | null | undefined) {
  const ws = getWorkspaceId()
  const qc = useQueryClient()
  return useQuery({
    queryKey: ['task', ws, id],
    enabled: !!id,
    queryFn: async () => {
      const st = await api<TaskState<T>>(`/analyses/${id}`)
      if (st.status !== 'running') {
        qc.invalidateQueries({ queryKey: ['tasks', ws] })
        if (st.runId) qc.invalidateQueries({ queryKey: ['workspace', ws] })
      }
      return st
    },
    refetchInterval: (q) => taskPollInterval(q.state, `${ws}:${id}`),
    retry: (n, e) => (e as { status?: number }).status !== 404 && n < 1, // a removed analysis will not come back
  })
}

// ---- result shapes -------------------------------------------------------
export interface Regulator {
  rank: number; name: string; score: number; libraries: { library: string; rank: number }[]; overlap: string[]
  /** RcisTarget: high = a motif annotated to the factor directly or by orthology; low = only through a similar motif. */
  confidence?: 'high' | 'low'
}
/** RcisTarget: one enriched motif, the factors annotated to it and the genes of the list it points to. */
export interface CisMotif { rank: number; motif: string; nes: number; auc: number; tfHigh: string[]; tfLow: string[]; genes: string[] }
export interface RegulatorResult {
  kind: 'tf' | 'kinase'; tool: string; citation: string; queried: number; libraries: string[]; regulators: Regulator[]; note: string
  /** Entries in the list (queried is what was sent: at most 3,000 gene symbols), and every entry left out. */
  total?: number; dropped?: string[]
  /** X2K: the score is a P-value and the overlap is substrates in the network (not genes of the list). */
  method?: 'x2k' | 'rcistarget'; scoreLabel?: string; overlapLabel?: string
  /** RcisTarget: the list's organism (its genes are not human) and the enriched motifs. */
  taxid?: number; species?: string; motifs?: CisMotif[]
  /** RcisTarget: all factors found, by confidence, and all enriched motifs (only the first low-confidence factors and motifs are sent). */
  factorsFound?: { high: number; low: number }; motifsFound?: number
  /** X2K, first step: transcription factors whose targets are enriched in the list. */
  tfs?: { rank: number; name: string; source: string; pvalue: number; targets: string[] }[]
  /** X2K: transcription factors, the proteins that connect them, and the kinases. */
  network?: { nodes: { id: string; label: string; type: 'tf' | 'kinase' | 'other' | string }[]; edges: { from: string; to: string }[] }
}
/** −log10 P of an X2K bar; a missing P-value (null) is drawn as 0, not as the longest bar. */
export const negLog10P = (p: number | null | undefined) => (p == null || !Number.isFinite(p) ? 0 : -Math.log10(Math.max(p, 1e-300)))
/** Kinase analysis methods (the server's `method`). */
export const KINASE_METHODS = { kea3: 'KEA3', x2k: 'X2K' } as const
export type KinaseMethod = keyof typeof KINASE_METHODS
/** Transcription factor methods: ChEA3 for human lists, RcisTarget (motif enrichment) for fly lists. */
export const TF_METHODS = { chea3: 'ChEA3', rcistarget: 'RcisTarget' } as const
export type TfMethod = keyof typeof TF_METHODS
/** Organisms RcisTarget covers (the server's CISTARGET_DBS). */
export const CISTARGET_TAXIDS = [7227]

export interface DrugRow {
  agent: string; mimic: number; reverse: number; upInUp?: number; downInDown?: number; upInDown?: number; downInUp?: number
  genesMimic: string[]; genesReverse: string[]
}
export interface DrugResult { kind: 'chemical' | 'crispr'; library: string; upCount: number; downCount: number; mimic: DrugRow[]; reverse: DrugRow[]; citation: string; note: string }

export interface ModuleTerm { id: string; name: string; source: string; p: number; size: number; genes?: string }
export interface NetModule { id: number; size: number; genes: string[]; label: string; terms: ModuleTerm[]; density: number }
export interface ModulesResult {
  modules: NetModule[]; membership: Record<string, number>; score: number; modularity: number; nodes: number; edges: number
  links?: { from: string; to: string; score: number }[]; method: string
}

export interface RobustTerm { id: string; name: string; source: string; padj: number; stability: number; randomRate: number; genes?: string }
export interface RobustnessResult {
  query: number; universe: number; sets: number; significant: number; randomSignificant: number[]; medianRandom: number; stable: number
  terms: RobustTerm[]; thresholds: { fdr: number; terms: number }[]; nBoot: number; nRandom: number; method: string
  /** Absent in results made before robustness checks had a background (they used the whole genome). */
  backgroundMode?: 'genome' | 'custom'; backgroundList?: string | null; backgroundSize?: number | null; outsideBackground?: number
}
/** The background a robustness check inherits when none is chosen. */
export interface InheritedBackground {
  origin: 'run' | 'measured' | 'genome'; listId?: string | null; name?: string | null; size?: number | null; run?: string | null
  /** Other runs of the same list that used another background. */
  mixed: { run: string; background: string }[]
}
export const inheritedBackgroundLabel = (b: InheritedBackground) => {
  const what = b.name ? `${b.name}${b.size ? ` (${b.size.toLocaleString()} IDs)` : ''}` : 'Whole genome'
  return b.origin === 'run' ? `Same as ${b.run}: ${what}` : b.origin === 'measured' ? `Measured genes of this list: ${what}` : what
}

export const TASK_INFO: Record<TaskType, { title: string; icon: string; text: string; tool: string }> = {
  tf: { title: 'Transcription factors', icon: 'tf', tool: 'ChEA3', text: 'Which transcription factors may control your genes (ChEA3 for human lists: ChIP-seq, co-expression and literature evidence; RcisTarget for fly lists: DNA motifs near the genes).' },
  kinase: { title: 'Kinases', icon: 'kinase', tool: 'KEA3', text: 'Kinases whose substrates and interactors are over-represented in your list (KEA3), or kinases upstream of its transcription factors (X2K).' },
  drugs: { title: 'Drugs & perturbations', icon: 'drugs', tool: 'LINCS L1000', text: 'Compounds or CRISPR knock-outs that reverse or mimic an up/down signature (LINCS L1000).' },
  modules: { title: 'Network modules', icon: 'modules', tool: 'STRING', text: 'Split the STRING network of a list into modules and find what each module does.' },
  robustness: { title: 'Robustness check', icon: 'robust', tool: 'MSigDB', text: 'Are the enriched terms stable? Random subsamples, random lists and FDR thresholds.' },
  metabolites: { title: 'Metabolite pathways', icon: 'metabolites', tool: 'KEGG', text: 'Pathway enrichment of metabolites or lipids (names, KEGG or ChEBI IDs) against KEGG pathways.' },
}
