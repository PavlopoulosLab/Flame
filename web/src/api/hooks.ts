import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { api, getWorkspaceId } from './client'
import type { AnalyteList, AppConfig, OrganismOption, Run, WorkspaceSummary } from './types'
import { MAX_LIST_IDS, MAX_RANKED_IDS } from '../lib/updown'
import { activeJobsDelay } from '../lib/poll'
import { freeListName } from '../lib/listName'

export function useConfig() {
  return useQuery({
    queryKey: ['config'],
    queryFn: () => api<AppConfig>('/config', { workspace: null }),
    staleTime: Infinity,
  })
}

/** Most IDs a list may hold (plain lists / ranked lists), as the server is configured. */
export function useListLimits() {
  const { data } = useConfig()
  return { maxIds: data?.limits.maxIdsPerList ?? MAX_LIST_IDS, maxRankedIds: data?.limits.maxRankedIds ?? MAX_RANKED_IDS }
}

/** Workspace summary; polls while any run is queued or running, less often as runs get older (lib/poll). */
export function useWorkspace(ws: string | undefined) {
  return useQuery({
    queryKey: ['workspace', ws],
    queryFn: () => api<WorkspaceSummary>('/workspace', { workspace: ws }),
    enabled: !!ws,
    refetchInterval: (q) => activeJobsDelay(`runs:${ws}`, q.state.data?.runs ?? []),
    retry: (count, err) => (err as { status?: number }).status !== 404 && count < 2,
  })
}

/** `base`, or "base (2)", "base (3)", … : the first name no list of the current workspace uses. */
export function useFreeListName(base: string) {
  const { data } = useWorkspace(getWorkspaceId() ?? undefined)
  return freeListName(base, (data?.lists ?? []).map((l) => l.name))
}

export function useOrganismSearch(q: string, tool?: string) {
  return useQuery({
    queryKey: ['organisms', q, tool ?? ''],
    queryFn: () =>
      api<OrganismOption[]>(
        `/organisms?q=${encodeURIComponent(q)}&limit=50${tool ? `&tool=${encodeURIComponent(tool)}` : ''}`,
        { workspace: null },
      ),
    enabled: q.length >= 2,
    staleTime: 5 * 60_000,
  })
}

export function useInvalidateWorkspace() {
  const qc = useQueryClient()
  return () => qc.invalidateQueries({ queryKey: ['workspace'] })
}

export interface CreateListBody {
  name: string
  ids?: string[]
  scores?: number[]
  ranked?: boolean
  text?: string
  skipFirstRow?: boolean
  organismTaxId: number
  analyteType?: string
  idFormat?: string
  meta?: Record<string, unknown>
  uniqueName?: boolean
  /** Every gene of the table the list was picked from: kept once as a background list and linked to this list. */
  measuredIds?: string[]
  measuredName?: string
}

export function useCreateList() {
  const invalidate = useInvalidateWorkspace()
  return useMutation({
    mutationFn: (body: CreateListBody) => api<AnalyteList>('/lists', { body }),
    onSuccess: invalidate,
  })
}

export function useRenameList() {
  const invalidate = useInvalidateWorkspace()
  return useMutation({
    mutationFn: ({ id, name }: { id: string; name: string }) =>
      api<AnalyteList>(`/lists/${encodeURIComponent(id)}`, { method: 'PATCH', body: { name } }),
    onSuccess: invalidate,
  })
}

/** What can be renamed in place: an enrichment run, an analysis or a variant annotation. */
export type RenameKind = 'run' | 'analysis' | 'variants'
const RENAME_PATH: Record<RenameKind, string> = { run: 'runs', analysis: 'analyses', variants: 'variants' }
/** Queries that show these titles, refreshed after a rename (comparisons label runs by their titles). */
const RENAME_QUERIES = ['workspace', 'tasks', 'task', 'variant-analyses', 'variants', 'variant', 'compare', 'compare-all', 'compare-stats', 'session-status']

/** Give a run or analysis your own title. An empty name goes back to the automatic title (runs and analyses). */
export function useRenameItem() {
  const qc = useQueryClient()
  return useMutation({
    // `ws`: the workspace the item belongs to, so an undo still reaches it after the user has switched workspace.
    mutationFn: ({ kind, id, name, ws }: { kind: RenameKind; id: string; name: string; ws?: string | null }) =>
      api<unknown>(`/${RENAME_PATH[kind]}/${encodeURIComponent(id)}`, { method: 'PATCH', body: { name }, ...(ws ? { workspace: ws } : {}) }),
    onSuccess: () => Promise.all(RENAME_QUERIES.map((k) => qc.invalidateQueries({ queryKey: [k] }))),
  })
}

/** Replace a list's contents (text: one ID per line, or "ID score" pairs for a ranked list). */
/** Query caches of results for a list's contents (key: [name, workspace, listId, ...]). */
export const LIST_CONTENT_CACHES = ['gene-annotation', 'list-annotations', 'list-ids']

export function useUpdateListContents() {
  const qc = useQueryClient()
  const invalidate = useInvalidateWorkspace()
  return useMutation({
    mutationFn: ({ id, text }: { id: string; text: string }) =>
      api<AnalyteList>(`/lists/${encodeURIComponent(id)}`, { method: 'PATCH', body: { text } }),
    onSuccess: (_data, { id }) => {
      // Drop cached results for the old IDs. These keys keep the list ID, which an edit does not change.
      qc.removeQueries({ predicate: (q) => LIST_CONTENT_CACHES.includes(String(q.queryKey[0])) && q.queryKey[2] === id })
      return invalidate()
    },
  })
}

export function useDeleteList() {
  const invalidate = useInvalidateWorkspace()
  return useMutation({
    mutationFn: (id: string) => api(`/lists/${encodeURIComponent(id)}`, { method: 'DELETE' }),
    onSuccess: invalidate,
  })
}

export interface StartRunsBody {
  listId: string
  paradigm?: 'ORA' | 'GSEA'
  tools: string[]
  sourceIds?: string[]
  datasources: string[]
  threshold?: number
  perTool?: Record<string, { threshold?: number; correction?: string; backgroundListId?: string }>
}

export interface StartRunsResult {
  created: string[]
  reused: string[]
  skipped: { tool: string; reason: string }[]
}

export function useStartRuns() {
  const invalidate = useInvalidateWorkspace()
  return useMutation({
    mutationFn: (body: StartRunsBody) => api<StartRunsResult>('/runs', { body }),
    onSuccess: invalidate,
  })
}

export function useDeleteRun() {
  const invalidate = useInvalidateWorkspace()
  return useMutation({
    // keepalive: the delete may be sent while the page closes (Undo commits on pagehide).
    mutationFn: (id: string) => api(`/runs/${encodeURIComponent(id)}`, { method: 'DELETE', keepalive: true }),
    onSuccess: invalidate,
  })
}

export const isFinished = (r: Run) => r.status === 'complete' || r.status === 'error'
