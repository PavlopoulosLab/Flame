import { useMemo, useState } from 'react'
import { ColorPicker } from '../../components/ChartTextControls'
import { categorical, usePaletteMode } from '../../lib/palette'
import { plural } from '../../lib/format'
import {
  addGenes, BASE_OPACITY, HIGHLIGHT_COLORS, HIGHLIGHT_SYMBOLS, MAX_LABELS, matchGenes, newGroup, OKABE_ITO, parseGeneQuery, recolourGroups,
  removeGene, updateGroup, type HighlightGroup, type Highlights, type HighlightSymbol,
} from '../../lib/volcanoHighlight'

const FILL_PRESETS = ['#111827', '#7c3aed', '#059669', '#d97706', '#db2777', '#0891b2', '#65a30d', '#92400e', '#dc2626', '#2563eb', '#E69F00', '#56B4E9', '#a1a1aa', '#ffffff']
const LINE_PRESETS = ['#000000', '#ffffff', '#52525b', '#a1a1aa', '#dc2626', '#2563eb', '#f97316', '#7c3aed']
const GENE_CHIPS = 80
const HALO_PRESETS = ['#ffffff', '#f4f4f5', '#fef9c3', '#000000', '#18181b', '#52525b']

/**
 * "Highlight genes" under the volcano: groups of genes typed by name or taken from the box / lasso
 * selection, each drawn in its own colour, shape and size, with optional labels. They are part of the
 * figure, so the downloaded image shows them.
 */
export function VolcanoHighlights({ value, onChange, geneIds, selectedGenes, labelsDropped }: {
  value: Highlights
  onChange: (h: Highlights) => void
  /** Every gene ID of the table (for matching typed names). */
  geneIds: string[]
  /** Genes currently selected on the plot (box / lasso / quick selection). */
  selectedGenes: string[]
  /** Labels left out (more than MAX_LABELS). */
  labelsDropped: number
}) {
  const { groups, options } = value
  const [query, setQuery] = useState('')
  const [target, setTarget] = useState<string>('')
  const [note, setNote] = useState<string | null>(null)
  const [open, setOpen] = useState<string | null>(null)
  const pm = usePaletteMode()
  const tableGenes = useMemo(() => new Set(geneIds), [geneIds])
  const active = groups.find((g) => g.id === target) ?? groups[0]
  const setGroups = (gs: HighlightGroup[]) => onChange({ ...value, groups: gs })
  const set = (id: string, patch: Partial<HighlightGroup>) => setGroups(updateGroup(groups, id, patch))

  /**
   * Genes go to the chosen group. With none yet, they form one set ("Highlighted genes"); more groups
   * are made only by the user (+ New group).
   */
  const into = (genes: string[]) => {
    if (!genes.length) return
    let gs = groups
    let id = active?.id
    if (!id) { const g = newGroup(gs); gs = [g]; id = g.id; setTarget(g.id) }
    setGroups(addGenes(gs, id, genes))
  }
  const addTyped = () => {
    const terms = parseGeneQuery(query)
    if (!terms.length) return
    const { found, missing } = matchGenes(terms, geneIds)
    into(found)
    setNote(found.length
      ? `Added ${plural(found.length, 'gene')}.${missing.length ? ` Not in this table: ${missing.slice(0, 12).join(', ')}${missing.length > 12 ? ` and ${missing.length - 12} more` : ''}.` : ''}`
      : `None of these genes is in this table: ${missing.slice(0, 12).join(', ')}${missing.length > 12 ? '…' : ''}`)
    if (found.length) setQuery('')
  }
  const addSelected = () => {
    into(selectedGenes)
    setNote(`Added ${plural(selectedGenes.length, 'selected gene')}.`)
  }
  const total = groups.reduce((n, g) => n + g.genes.filter((x) => tableGenes.has(x)).length, 0)

  return (
    <section className="hl-panel card stack-sm" aria-label="Highlight genes">
      <div className="row between wrap">
        <h3 className="save-heading" style={{ margin: 0 }}>Highlight genes in the figure</h3>
        <span className="muted small">Drawn on the plot and in the downloaded image · {plural(total, 'gene')} highlighted</span>
      </div>
      <p className="muted small" style={{ margin: 0 }}>
        Type gene names, or select genes on the plot (box or lasso) and add them; their names are written on the plot (drag a name to move it). To colour sets of genes differently, make groups with <em>+ New group</em>.
      </p>
      <div className="hl-add">
        {groups.length > 1 && (
          <label className="small hl-target">Add to
            <select className="input input-sm" value={active?.id ?? ''} onChange={(e) => setTarget(e.target.value)} aria-label="Group to add genes to">
              {groups.map((g) => <option key={g.id} value={g.id}>{g.name}</option>)}
            </select>
          </label>
        )}
        <input className="input input-sm hl-query" value={query} placeholder="Gene names, e.g. TP53, MYC, HOX* (comma, space or new line)" aria-label="Gene names to highlight"
          onChange={(e) => setQuery(e.target.value)} onKeyDown={(e) => { if (e.key === 'Enter') { e.preventDefault(); addTyped() } }} />
        <button type="button" className="btn btn-secondary btn-sm" disabled={!query.trim()} onClick={() => addTyped()} title="Or press Enter">Add</button>
        <button type="button" className="btn btn-secondary btn-sm" disabled={!selectedGenes.length} onClick={() => addSelected()}
          title="The genes selected on the plot with the box or lasso (or a quick selection)">Add selected ({selectedGenes.length.toLocaleString()})</button>
        <button type="button" className="btn btn-ghost btn-sm" onClick={() => { const g = newGroup(groups); setGroups([...groups, g]); setTarget(g.id); setOpen(g.id) }}>+ New group</button>
      </div>
      {note && <p className="muted small" role="status" style={{ margin: 0 }}>{note}</p>}

      {groups.map((g) => {
        const inTable = g.genes.filter((x) => tableGenes.has(x))
        const expanded = open === g.id
        return (
          <div key={g.id} className={`hl-group${groups.length > 1 && g.id === active?.id ? ' active' : ''}`}>
            <div className="hl-group-head">
              <input type="checkbox" checked={g.visible} onChange={(e) => set(g.id, { visible: e.target.checked })} aria-label={`Show ${g.name}`} title="Show this group" />
              <ColorPicker label={`${g.name} fill`} value={g.color} fallback={HIGHLIGHT_COLORS[0]} defaultName="Default" presets={FILL_PRESETS}
                onChange={(c) => set(g.id, { color: c || HIGHLIGHT_COLORS[0] })} />
              <SymbolPreview g={g} />
              <input className="input input-sm hl-name" value={g.name} aria-label="Group name (legend)" onChange={(e) => set(g.id, { name: e.target.value })}
                onFocus={() => setTarget(g.id)} />
              <span className="muted small">{plural(inTable.length, 'gene')}{inTable.length < g.genes.length ? ` (+${g.genes.length - inTable.length} not in table)` : ''}</span>
              <span className="hl-spacer" />
              <button type="button" className="btn btn-ghost btn-sm" aria-expanded={expanded} onClick={() => setOpen(expanded ? null : g.id)}>{expanded ? 'Hide style' : 'Style…'}</button>
              <button type="button" className="btn btn-ghost btn-sm" disabled={!g.genes.length} onClick={() => set(g.id, { genes: [] })}>Empty</button>
              <button type="button" className="btn btn-ghost btn-sm" aria-label={`Delete ${g.name}`} title="Delete group"
                onClick={() => setGroups(groups.filter((x) => x.id !== g.id))}>✕</button>
            </div>
            {expanded && <GroupStyle g={g} set={(p) => set(g.id, p)} />}
            {g.genes.length > 0 && (
              <div className="hl-genes">
                {g.genes.slice(0, GENE_CHIPS).map((x) => (
                  <span key={x} className={`hl-gene${tableGenes.has(x) ? '' : ' missing'}`} title={tableGenes.has(x) ? x : `${x} is not in this table`}>
                    {x}<button type="button" aria-label={`Remove ${x}`} onClick={() => setGroups(removeGene(groups, g.id, x))}>×</button>
                  </span>
                ))}
                {g.genes.length > GENE_CHIPS && <span className="muted small">and {(g.genes.length - GENE_CHIPS).toLocaleString()} more</span>}
              </div>
            )}
          </div>
        )
      })}

      {groups.length > 0 && (
        <div className="hl-options">
          <label className="small hl-range">Other genes
            <input type="range" min={0.05} max={1} step={0.05} value={options.othersOpacity} aria-label="Opacity of the genes not highlighted"
              onChange={(e) => onChange({ ...value, options: { ...options, othersOpacity: Number(e.target.value) } })} />
            <span className="muted">{Math.round(options.othersOpacity * 100)}%</span>
          </label>
          <label className="check small"><input type="checkbox" checked={options.legend} onChange={(e) => onChange({ ...value, options: { ...options, legend: e.target.checked } })} /> In legend</label>
          <label className="check small"><input type="checkbox" checked={options.arrows} onChange={(e) => onChange({ ...value, options: { ...options, arrows: e.target.checked } })} /> Label lines</label>
          <label className="check small" title="An outline around every label (colour and width per group, under Style)"><input type="checkbox" checked={groups.every((g) => g.halo)}
            onChange={(e) => setGroups(groups.map((g) => ({ ...g, halo: e.target.checked })))} /> Label halos</label>
          <label className="check small"><input type="checkbox" checked={options.labelBox} onChange={(e) => onChange({ ...value, options: { ...options, labelBox: e.target.checked } })} /> Label boxes</label>
          <span className="small muted">Recolour groups:</span>
          <button type="button" className="btn btn-ghost btn-sm" onClick={() => setGroups(recolourGroups(groups, HIGHLIGHT_COLORS))}>Highlight set</button>
          <button type="button" className="btn btn-ghost btn-sm" onClick={() => setGroups(recolourGroups(groups, OKABE_ITO))}>Colour-blind safe</button>
          <button type="button" className="btn btn-ghost btn-sm" onClick={() => setGroups(recolourGroups(groups, categorical(pm)))}>Current palette</button>
          <button type="button" className="btn btn-ghost btn-sm" disabled={!Object.keys(value.offsets).length} onClick={() => onChange({ ...value, offsets: {} })}>Reset label positions</button>
          {options.othersOpacity !== BASE_OPACITY && <button type="button" className="btn btn-ghost btn-sm" onClick={() => onChange({ ...value, options: { ...options, othersOpacity: BASE_OPACITY } })}>Reset fading</button>}
        </div>
      )}
      {labelsDropped > 0 && <p className="muted small" style={{ margin: 0 }}>Labels are drawn for the {MAX_LABELS} most significant highlighted genes; {labelsDropped.toLocaleString()} more are highlighted without a label.</p>}
    </section>
  )
}

/** The group's point as drawn: fill, outline and shape. */
function SymbolPreview({ g }: { g: HighlightGroup }) {
  const s = 16, c = s / 2, r = 6
  const paint = { fill: g.color, fillOpacity: g.opacity, stroke: g.outlineWidth ? g.outline : 'none', strokeWidth: Math.min(2.5, g.outlineWidth) }
  const shape = (() => {
    switch (g.symbol) {
      case 'square': return <rect x={c - r} y={c - r} width={2 * r} height={2 * r} {...paint} />
      case 'diamond': return <polygon points={`${c},${c - r} ${c + r},${c} ${c},${c + r} ${c - r},${c}`} {...paint} />
      case 'triangle-up': return <polygon points={`${c},${c - r} ${c + r},${c + r * 0.7} ${c - r},${c + r * 0.7}`} {...paint} />
      case 'triangle-down': return <polygon points={`${c},${c + r} ${c + r},${c - r * 0.7} ${c - r},${c - r * 0.7}`} {...paint} />
      case 'star': return <polygon points={Array.from({ length: 10 }, (_, i) => { const a = (Math.PI * i) / 5 - Math.PI / 2, rr = i % 2 ? r * 0.45 : r; return `${c + rr * Math.cos(a)},${c + rr * Math.sin(a)}` }).join(' ')} {...paint} />
      case 'hexagon': return <polygon points={Array.from({ length: 6 }, (_, i) => { const a = (Math.PI * i) / 3; return `${c + r * Math.cos(a)},${c + r * Math.sin(a)}` }).join(' ')} {...paint} />
      case 'cross': return <path d={`M${c - 2},${c - r}h4v${r - 2}h${r - 2}v4h-${r - 2}v${r - 2}h-4v-${r - 2}h-${r - 2}v-4h${r - 2}z`} {...paint} />
      case 'x': return <g transform={`rotate(45 ${c} ${c})`}><path d={`M${c - 2},${c - r}h4v${r - 2}h${r - 2}v4h-${r - 2}v${r - 2}h-4v-${r - 2}h-${r - 2}v-4h${r - 2}z`} {...paint} /></g>
      default: return <circle cx={c} cy={c} r={r} {...paint} />
    }
  })()
  return <svg width={s} height={s} aria-hidden="true" className="hl-preview">{shape}</svg>
}

/** Every style setting of one group. */
function GroupStyle({ g, set }: { g: HighlightGroup; set: (p: Partial<HighlightGroup>) => void }) {
  const range = (label: string, key: 'size' | 'opacity' | 'outlineWidth' | 'labelSize' | 'haloWidth', min: number, max: number, step: number, fmt: (v: number) => string) => (
    <label className="small hl-range">{label}
      <input type="range" min={min} max={max} step={step} value={g[key]} aria-label={`${g.name}: ${label}`} onChange={(e) => set({ [key]: Number(e.target.value) })} />
      <span className="muted">{fmt(g[key])}</span>
    </label>
  )
  return (
    <div className="hl-style">
      <div className="hl-style-row">
        <span className="small hl-style-title">Points</span>
        <span className="small hl-range">Fill <ColorPicker label={`${g.name} fill`} value={g.color} fallback={HIGHLIGHT_COLORS[0]} defaultName="Default" presets={FILL_PRESETS} onChange={(c) => set({ color: c || HIGHLIGHT_COLORS[0] })} /></span>
        <label className="small hl-range">Shape
          <select className="input input-sm" value={g.symbol} onChange={(e) => set({ symbol: e.target.value as HighlightSymbol })} aria-label={`${g.name}: shape`}>
            {HIGHLIGHT_SYMBOLS.map((s) => <option key={s.value} value={s.value}>{s.label}</option>)}
          </select>
        </label>
        {range('Size', 'size', 3, 30, 1, (v) => `${v} px`)}
        {range('Opacity', 'opacity', 0.1, 1, 0.05, (v) => `${Math.round(v * 100)}%`)}
      </div>
      <div className="hl-style-row">
        <span className="small hl-style-title">Outline</span>
        <span className="small hl-range">Colour <ColorPicker label={`${g.name} outline`} value={g.outline} fallback="#000000" defaultName="Black" presets={LINE_PRESETS} onChange={(c) => set({ outline: c || '#000000' })} /></span>
        {range('Width', 'outlineWidth', 0, 6, 0.5, (v) => (v ? `${v} px` : 'none'))}
      </div>
      <div className="hl-style-row">
        <span className="small hl-style-title">Labels</span>
        <label className="check small"><input type="checkbox" checked={g.labels} onChange={(e) => set({ labels: e.target.checked })} /> Gene names</label>
        {g.labels && <>
          <span className="small hl-range">Colour <ColorPicker label={`${g.name} label`} value={g.labelColor} fallback="#3f3f46" defaultName="Text colour" presets={['#3f3f46', ...FILL_PRESETS.slice(0, 10)]} onChange={(c) => set({ labelColor: c })} />
            <button type="button" className="btn btn-ghost btn-sm" onClick={() => set({ labelColor: g.color })} title="Labels in the group's fill colour">= fill</button></span>
          {range('Size', 'labelSize', 6, 28, 1, (v) => `${v} pt`)}
          <label className="check small"><input type="checkbox" checked={g.labelBold} onChange={(e) => set({ labelBold: e.target.checked })} /> Bold</label>
          <label className="check small" title="An outline around the letters, so names stay readable over points and lines"><input type="checkbox" checked={g.halo} onChange={(e) => set({ halo: e.target.checked })} /> Halo</label>
          {g.halo && <>
            <span className="small hl-range">Halo colour <ColorPicker label={`${g.name} halo`} value={g.haloColor} fallback="#ffffff" defaultName="White" presets={HALO_PRESETS} onChange={(c) => set({ haloColor: c || '#ffffff' })} /></span>
            {range('Halo width', 'haloWidth', 0.5, 6, 0.5, (v) => `${v} px`)}
          </>}
        </>}
      </div>
    </div>
  )
}
