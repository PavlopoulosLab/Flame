import { useState, type ReactNode } from 'react'
import { CopyButton } from './ui'

/** One row of a parameters box: a label and its value (rows with no value are left out). */
export type ParamRow = [label: string, value: ReactNode, copy?: string]

const OPEN_KEY = 'flame-params-open'

/** "12,426 IDs": a count with thousands separators and its word. */
export const count = (n: number, word: string, pluralWord = `${word}s`) => `${n.toLocaleString()} ${n === 1 ? word : pluralWord}`

/** The rows that have a value. */
export const shownRows = (rows: (ParamRow | null | false | undefined)[]) =>
  rows.filter((r): r is ParamRow => !!r && r[1] !== null && r[1] !== undefined && r[1] !== '')

/** Plain text of the rows, one "Label: value" per line, for the Copy button. */
export const paramsText = (rows: ParamRow[]) =>
  rows.map(([label, value, copy]) => `${label}: ${copy ?? (typeof value === 'string' || typeof value === 'number' ? String(value) : '')}`).join('\n')

/**
 * A small box with the parameters an analysis was run with, shown on the left of its results.
 * Folded or open is remembered (one choice for every results page).
 */
export function ParamsBox({ rows, title = 'Parameters', actions, className = '' }: {
  rows: (ParamRow | null | false | undefined)[]; title?: string; actions?: ReactNode; className?: string
}) {
  const shown = shownRows(rows)
  const [open, setOpen] = useState(() => { try { return localStorage.getItem(OPEN_KEY) !== '0' } catch { return true } })
  if (!shown.length) return null
  return (
    <details className={`params-box ${className}`.trim()} open={open} aria-label={title}
      onToggle={(e) => {
        const o = (e.currentTarget as HTMLDetailsElement).open
        setOpen(o)
        try { localStorage.setItem(OPEN_KEY, o ? '1' : '0') } catch { /* storage full or blocked */ }
      }}>
      <summary><h2>{title}</h2></summary>
      <dl className="params-list">
        {shown.map(([label, value]) => (
          <div key={label} className="params-row"><dt>{label}</dt><dd>{value}</dd></div>
        ))}
      </dl>
      <div className="params-actions">
        <CopyButton text={paramsText(shown)} label="Copy" title="Copy these parameters as text (for a methods section or a lab notebook)" compact />
        {actions}
      </div>
    </details>
  )
}
