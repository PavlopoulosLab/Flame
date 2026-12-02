import { createElement, useEffect, useRef, useState, type ReactNode } from 'react'
import { getWorkspaceId } from '../api/client'
import { useRenameItem, type RenameKind } from '../api/hooks'
import { ErrorNote } from './ui'
import { useUndoToast } from './Undo'

export const MAX_TITLE_CHARS = 80

/** The rename to send: the trimmed text, or '' to go back to the automatic title (when there is one). */
export function renameTarget(draft: string, autoTitle?: string): string | null {
  const v = draft.replace(/[\u0000-\u001f\u007f]/g, '').trim()
  if (!v) return autoTitle ? '' : null      // a variant annotation must keep a name
  if (autoTitle && v === autoTitle) return ''   // typing the automatic title back is the same as resetting
  return v.slice(0, MAX_TITLE_CHARS)
}

/** Pencil icon of the rename button. */
const Pencil = () => (
  <svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" strokeWidth="2" strokeLinecap="round" strokeLinejoin="round" aria-hidden="true">
    <path d="M12 20h9" /><path d="M16.5 3.5a2.1 2.1 0 0 1 3 3L7 19l-4 1 1-4Z" />
  </svg>
)

/**
 * A title the user can rename in place. The pencil opens a field: Enter saves, Escape cancels. For runs and analyses
 * an empty field (or "Use automatic") goes back to the automatic title, e.g. "g:Profiler (3)". The rename can be undone.
 */
export function RenameTitle({ kind, id, title, name, autoTitle, children, compact, heading, headingClassName, icon, suffix }: {
  kind: RenameKind; id: string
  /** The title shown now. */
  title: string
  /** The user's own title, if any. */
  name?: string | null
  /** The automatic title (runs and analyses); without it the name cannot be emptied. */
  autoTitle?: string
  /** What is shown when not editing (defaults to the title). */
  children?: ReactNode
  /** Smaller field, for the history list. */
  compact?: boolean
  /** Show the title as this heading (with `icon` before it and `suffix` after it). While renaming, the field replaces
   *  the heading rather than sitting inside it. */
  heading?: 'h1' | 'h2' | 'h3'
  headingClassName?: string
  icon?: ReactNode
  suffix?: ReactNode
}) {
  const rename = useRenameItem()
  const undoToast = useUndoToast()
  const [draft, setDraft] = useState<string | null>(null)
  const custom = !!name && name !== autoTitle
  // After saving or cancelling, keyboard focus goes back to the pencil.
  const pencilRef = useRef<HTMLButtonElement>(null)
  const wasEditing = useRef(false)
  useEffect(() => {
    if (draft === null && wasEditing.current) pencilRef.current?.focus()
    wasEditing.current = draft !== null
  }, [draft])
  const save = (value: string) => {
    const next = renameTarget(value, autoTitle)
    if (next === null || next === (custom ? name : '')) { setDraft(null); return }
    const before = custom ? name! : ''
    const ws = getWorkspaceId()
    rename.mutate({ kind, id, name: next, ws }, {
      onSuccess: () => {
        setDraft(null)
        undoToast(next ? `Renamed to "${next}".` : `Back to "${autoTitle}".`, () => rename.mutateAsync({ kind, id, name: before, ws }))
      },
    })
  }
  if (draft === null) {
    const pencil = (
      <button type="button" ref={pencilRef} className="icon-btn rename-btn" aria-label={`Rename ${title}`} title="Rename"
        onClick={(e) => { e.stopPropagation(); rename.reset(); setDraft(custom ? name! : title) }}><Pencil /></button>
    )
    const text = children ?? <span className="rename-text">{title}</span>
    if (heading) return createElement(heading, { className: headingClassName }, icon, ' ', <span className="rename-title">{text}{pencil}</span>, suffix)
    return <span className="rename-title">{text}{pencil}</span>
  }
  const form = (
    <form className={`rename-form${compact ? ' compact' : ''}`} onClick={(e) => e.stopPropagation()}
      onSubmit={(e) => { e.preventDefault(); save(draft) }}>
      <input className="input input-sm" autoFocus value={draft} maxLength={MAX_TITLE_CHARS} aria-label={`New title for ${title}`}
        placeholder={autoTitle ? `Empty: ${autoTitle}` : 'Name'} onFocus={(e) => e.currentTarget.select()}
        onChange={(e) => setDraft(e.target.value)} onKeyDown={(e) => { if (e.key === 'Escape') { e.preventDefault(); setDraft(null) } }} />
      <button className="btn btn-sm btn-primary" disabled={rename.isPending || (!autoTitle && !draft.trim())}>Save</button>
      {autoTitle && custom && (
        <button type="button" className="btn btn-sm btn-ghost" disabled={rename.isPending} title={`Go back to "${autoTitle}"`} onClick={() => save('')}>Use automatic</button>
      )}
      <button type="button" className="btn btn-sm btn-ghost" onClick={() => setDraft(null)}>Cancel</button>
      {rename.error && <div className="rename-error"><ErrorNote error={rename.error} /></div>}
    </form>
  )
  return heading ? <div className={`rename-head ${headingClassName ?? ''}`}>{icon}{form}</div> : form
}
