import { useQueryClient } from '@tanstack/react-query'
import { createContext, useContext, useEffect, useState, type ReactNode } from 'react'

export interface UndoItem {
  id: number
  message: string
  undo: () => void | Promise<unknown>
  commit?: () => void | Promise<unknown>
  info?: boolean   // a plain notice (e.g. a failed undo): no Undo button
}

const UndoCtx = createContext<(message: string, undo: UndoItem['undo'], commit?: UndoItem['commit'], ms?: number) => void>(() => {})

/** Thrown by an undo that brought back only part of what it should: its message is shown as is. */
export class PartialUndo extends Error {}

const run = (f: () => void | Promise<unknown>) => { try { return Promise.resolve(f()) } catch (e) { return Promise.reject(e) } }

/** The toast queue, kept outside React state so each undo or commit runs exactly once (never inside a state updater).
 *  `onChange` gets the visible toasts; at most `max` show at once, and the oldest is committed when pushed out. */
export function createUndoQueue(onChange: (items: UndoItem[]) => void, max = 3) {
  let items: UndoItem[] = []
  let seq = 0
  const timers = new Map<number, ReturnType<typeof setTimeout>>()
  const set = (next: UndoItem[]) => { items = next; onChange(items) }
  const add = (item: Omit<UndoItem, 'id'>, ms: number) => {
    items.slice(0, Math.max(0, items.length - max + 1)).forEach((i) => finish(i.id, false))
    const id = ++seq
    set([...items, { ...item, id }])
    timers.set(id, setTimeout(() => finish(id, false), ms))
  }
  // A failed undo is said in a toast of its own (it used to be silent).
  const notify = (message: string) => add({ message, undo: () => {}, info: true }, 10_000)
  function finish(id: number, undone: boolean) {
    const item = items.find((i) => i.id === id)
    if (!item) return
    set(items.filter((i) => i.id !== id))
    clearTimeout(timers.get(id)); timers.delete(id)
    if (item.info) return
    if (undone) run(item.undo).catch((e) => notify(e instanceof PartialUndo ? e.message : `Undo did not work. ${e instanceof Error && e.message ? e.message : 'Please try again.'}`))
    else if (item.commit) run(item.commit).catch(() => {})
  }
  return {
    push: (message: string, undo: UndoItem['undo'], commit?: UndoItem['commit'], ms = 8000) => add({ message, undo, commit }, ms),
    finish,
    /** Undo the newest undoable toast; false if there is none. */
    undoLast: () => { const last = [...items].reverse().find((i) => !i.info); if (last) finish(last.id, true); return !!last },
    /** The page is going away: commit everything now and clear the toasts, so none is left to undo after a restore. */
    drain: () => { items.filter((i) => !i.info).forEach((i) => finish(i.id, false)); set([]); timers.forEach((t) => clearTimeout(t)); timers.clear() },
  }
}

/** Toast with an Undo button. `commit` runs when the toast expires without being undone. */
export function UndoProvider({ children }: { children: ReactNode }) {
  const [items, setItems] = useState<UndoItem[]>([])
  const [q] = useState(() => createUndoQueue(setItems))
  const qc = useQueryClient()

  // Ctrl/⌘+Z undoes the most recent action while its toast is visible.
  useEffect(() => {
    const onKey = (e: KeyboardEvent) => {
      if (!(e.metaKey || e.ctrlKey) || e.key.toLowerCase() !== 'z' || e.shiftKey) return
      const t = e.target as HTMLElement | null
      if (t && (t.tagName === 'INPUT' || t.tagName === 'TEXTAREA' || t.isContentEditable)) return
      if (q.undoLast()) { e.preventDefault(); e.stopImmediatePropagation() }
    }
    window.addEventListener('keydown', onKey, true)
    return () => window.removeEventListener('keydown', onKey, true)
  }, [q])

  // Commit pending actions if the page is closed or put in the back/forward cache, and
  // refresh the workspace when such a page comes back, so removed items drop out.
  useEffect(() => {
    const onHide = () => q.drain()
    const onShow = (e: PageTransitionEvent) => {
      if (e.persisted) { qc.invalidateQueries({ queryKey: ['workspace'] }); qc.invalidateQueries({ queryKey: ['session-status'] }) }
    }
    window.addEventListener('pagehide', onHide)
    window.addEventListener('pageshow', onShow)
    return () => { window.removeEventListener('pagehide', onHide); window.removeEventListener('pageshow', onShow) }
  }, [q, qc])

  return (
    <UndoCtx.Provider value={q.push}>
      {children}
      <div className="toasts" role="status" aria-live="polite">
        {items.map((i) => (
          <div key={i.id} className="toast">
            <span>{i.message}</span>
            {!i.info && <button className="btn btn-sm btn-secondary" onClick={() => q.finish(i.id, true)}>Undo</button>}
            <button className="icon-btn" aria-label="Dismiss" onClick={() => q.finish(i.id, false)}>×</button>
          </div>
        ))}
      </div>
    </UndoCtx.Provider>
  )
}

export const useUndoToast = () => useContext(UndoCtx)

export function UndoRedoButtons({ h }: { h: { undo: () => void; redo: () => void; canUndo: boolean; canRedo: boolean } }) {
  const mac = typeof navigator !== 'undefined' && /Mac/i.test(navigator.platform)
  return (
    <span className="undo-redo" role="group" aria-label="Undo and redo">
      <button className="icon-btn" onClick={h.undo} disabled={!h.canUndo} title={`Undo (${mac ? '⌘' : 'Ctrl'}+Z)`} aria-label="Undo">↶</button>
      <button className="icon-btn" onClick={h.redo} disabled={!h.canRedo} title={`Redo (${mac ? '⌘⇧' : 'Ctrl+Shift+'}Z)`} aria-label="Redo">↷</button>
    </span>
  )
}
