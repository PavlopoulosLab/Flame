import { useQuery } from '@tanstack/react-query'
import { useState } from 'react'
import { api } from '../../api/client'
import type { Run } from '../../api/types'
import { plural } from '../../lib/format'
import { activeJobsDelay } from '../../lib/poll'
import { TASK_INFO, taskTool, useTasks, type TaskSummary } from '../analyses/tasks'
import { RenameTitle } from '../../components/RenameTitle'

/** A variant annotation, as GET /variants lists it. */
export interface VariantSummary { id: string; name: string; status: string; inputCount: number; created: number; error?: string }

export type HistoryKind = 'run' | 'analysis' | 'variants'
export interface HistoryItem {
  /** Type of a background analysis (tf, drugs, robustness…). */
  taskType?: string
  key: string; kind: HistoryKind; id: string; title: string; detail: string
  status: 'queued' | 'running' | 'complete' | 'error'; time: number
  /** The user's own title, and the automatic one it replaces (runs and analyses). */
  name?: string | null; autoTitle?: string
}
const RENAME_KIND = { run: 'run', analysis: 'analysis', variants: 'variants' } as const

const statusOf = (s: string): HistoryItem['status'] => (s === 'queued' || s === 'running' || s === 'error' ? s : 'complete')

/** Every analysis of the workspace, newest first: enrichment runs, Regulators & drugs analyses and variant annotations. */
export function historyItems(runs: readonly Run[], tasks: readonly TaskSummary[], variants: readonly VariantSummary[]): HistoryItem[] {
  const items: HistoryItem[] = [
    ...runs.map((r) => ({
      key: `run:${r.id}`, kind: 'run' as const, id: r.id, title: r.title || r.tool, status: statusOf(r.status), time: r.created,
      name: r.name ?? null, autoTitle: r.autoTitle,
      detail: `${r.paradigm === 'GSEA' ? 'GSEA' : 'Enrichment'} · ${r.listName}${r.status === 'complete' && r.resultCount != null ? ` · ${plural(r.resultCount, 'term')}` : ''}`,
    })),
    // A finished metabolite analysis became a run (runId): that run row stands for it, so it is not listed twice.
    ...tasks.filter((t) => !t.runId).map((t) => ({
      key: `analysis:${t.id}`, kind: 'analysis' as const, taskType: t.type, id: t.id, title: t.label, status: statusOf(t.status), time: t.started,
      name: t.name ?? null, autoTitle: t.autoLabel,
      detail: `${TASK_INFO[t.type]?.title ?? t.type} · ${taskTool(t) ?? ''}`,
    })),
    ...variants.map((v) => ({
      key: `variants:${v.id}`, kind: 'variants' as const, id: v.id, title: v.name, status: statusOf(v.status), time: v.created, name: v.name,
      detail: `Variant annotation · ${plural(v.inputCount, 'variant')}`,
    })),
  ]
  return items.sort((a, b) => b.time - a.time || a.key.localeCompare(b.key))
}

/** "just now", "5 min ago", "3 h ago", or the date. */
export function whenText(t: number, now = Date.now() / 1000): string {
  const s = Math.max(0, now - t)
  if (s < 60) return 'just now'
  if (s < 3600) return `${Math.floor(s / 60)} min ago`
  if (s < 86400) return `${Math.floor(s / 3600)} h ago`
  return new Date(t * 1000).toLocaleDateString('en-GB', { day: 'numeric', month: 'short' })
}

const OPEN_KEY = 'flame-history-open'
const SHOWN = 12

/** "Analysis history": a collapsible list, under the lists, of everything run in this workspace, each linking to its result. */
export function AnalysisHistory({ ws, runs, onOpen }: {
  ws: string; runs: readonly Run[]; onOpen: (item: HistoryItem) => void
}) {
  const tasks = useTasks()
  const variants = useQuery({
    queryKey: ['variant-analyses', ws],
    queryFn: () => api<VariantSummary[]>('/variants'),
    refetchInterval: (q) => activeJobsDelay(`variants:${ws}`, q.state.data ?? []),
  })
  const [open, setOpen] = useState(() => { try { return localStorage.getItem(OPEN_KEY) !== '0' } catch { return true } })
  const [all, setAll] = useState(false)
  const items = historyItems(runs, tasks.data ?? [], variants.data ?? [])
  const shown = all ? items : items.slice(0, SHOWN)
  const toggle = (v: boolean) => { setOpen(v); try { localStorage.setItem(OPEN_KEY, v ? '1' : '0') } catch { /* storage unavailable */ } }
  return (
    <details className="rail-section history" open={open} onToggle={(e) => toggle((e.currentTarget as HTMLDetailsElement).open)}>
      <summary className="rail-head">
        <h2>Analysis history</h2>
        <span className="muted small">{items.length || ''}</span>
      </summary>
      {!items.length ? <p className="muted small">Enrichment runs and analyses you start appear here, newest first.</p> : (
        <ul className="history-list">
          {shown.map((h) => (
            <li key={h.key} className="history-row">
              <RenameTitle kind={RENAME_KIND[h.kind]} id={h.id} title={h.title} name={h.name} autoTitle={h.autoTitle} compact>
                <button type="button" className={`history-item history-${h.status}`} onClick={() => onOpen(h)}
                  title={h.status === 'complete' ? 'Open the result' : h.status === 'error' ? 'Failed: open to see why' : 'Still running: open to follow it'}>
                  <span className={`history-dot history-dot-${h.status}`} aria-label={h.status} />
                  <span className="history-text">
                    <span className="history-title">{h.title}</span>
                    <span className="history-detail muted small">{h.detail} · {h.status === 'complete' ? whenText(h.time) : h.status === 'error' ? 'failed' : h.status}</span>
                  </span>
                </button>
              </RenameTitle>
            </li>
          ))}
        </ul>
      )}
      {items.length > SHOWN && (
        <button type="button" className="btn btn-ghost btn-sm" onClick={() => setAll((a) => !a)}>{all ? 'Show fewer' : `Show all ${items.length}`}</button>
      )}
    </details>
  )
}
