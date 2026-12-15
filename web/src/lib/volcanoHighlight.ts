/**
 * Highlighted genes of a volcano plot: named groups of genes, each drawn in its own style (fill,
 * outline, shape, size, opacity) with optional gene-name labels. They are ordinary traces and
 * annotations of the chart, so they are part of the figure and of its exported image (unlike the
 * box / lasso selection, which an export may leave out).
 */
import { OWN_COLOURS } from './chartColors'

export type HighlightSymbol = 'circle' | 'square' | 'diamond' | 'triangle-up' | 'triangle-down' | 'star' | 'hexagon' | 'cross' | 'x'
export const HIGHLIGHT_SYMBOLS: { value: HighlightSymbol; label: string }[] = [
  { value: 'circle', label: '● Circle' }, { value: 'square', label: '■ Square' }, { value: 'diamond', label: '◆ Diamond' },
  { value: 'triangle-up', label: '▲ Triangle' }, { value: 'triangle-down', label: '▼ Triangle down' }, { value: 'star', label: '★ Star' },
  { value: 'hexagon', label: '⬢ Hexagon' }, { value: 'cross', label: '✚ Cross' }, { value: 'x', label: '✖ X' },
]

export interface HighlightGroup {
  id: string
  name: string
  /** Gene IDs as written in the table. */
  genes: string[]
  /** #rrggbb */
  color: string
  outline: string
  outlineWidth: number
  size: number
  symbol: HighlightSymbol
  opacity: number
  /** Gene names written next to the points. */
  labels: boolean
  /** '' = the chart's text colour. */
  labelColor: string
  labelSize: number
  labelBold: boolean
  /** An outline ("halo") around the label text, so it reads over points and lines. */
  halo: boolean
  haloColor: string
  /** Halo thickness in px. */
  haloWidth: number
  visible: boolean
}

export interface HighlightOptions {
  /** Opacity of the genes that are not highlighted (0.75 = as usual). */
  othersOpacity: number
  /** Highlight groups in the legend. */
  legend: boolean
  /** A line from each label to its point. */
  arrows: boolean
  /** A white box behind each label. */
  labelBox: boolean
}

export interface Highlights {
  groups: HighlightGroup[]
  options: HighlightOptions
  /** Label positions moved by the user (pixels from the point), by label name. */
  offsets: Record<string, { ax: number; ay: number }>
}

/** Default group colours: strong, distinct from the volcano's up (red) / down (blue) / grey. */
export const HIGHLIGHT_COLORS = ['#111827', '#7c3aed', '#059669', '#d97706', '#db2777', '#0891b2', '#65a30d', '#92400e']
/** The Okabe–Ito colour-blind safe set. */
export const OKABE_ITO = ['#000000', '#E69F00', '#56B4E9', '#009E73', '#F0E442', '#0072B2', '#D55E00', '#CC79A7']
/** Labels drawn at most (more make the plot slow and unreadable). */
export const MAX_LABELS = 300
export const BASE_OPACITY = 0.75

export const DEFAULT_OPTIONS: HighlightOptions = { othersOpacity: BASE_OPACITY, legend: true, arrows: true, labelBox: false }
export const EMPTY_HIGHLIGHTS: Highlights = { groups: [], options: DEFAULT_OPTIONS, offsets: {} }

let seq = 0
export function newGroup(existing: HighlightGroup[], name?: string): HighlightGroup {
  const n = existing.length
  let id = ''
  do { id = `g${Date.now().toString(36)}${(seq++).toString(36)}` } while (existing.some((g) => g.id === id))
  const taken = new Set(existing.map((g) => g.name))
  let k = n + 1
  while (!name && taken.has(`Group ${k}`)) k++
  return {
    // The first set is just "the highlighted genes"; groups the user adds are numbered.
    id, name: name ?? (n ? `Group ${k}` : 'Highlighted genes'), genes: [], color: HIGHLIGHT_COLORS[n % HIGHLIGHT_COLORS.length], outline: '#000000', outlineWidth: 1,
    size: 10, symbol: 'circle', opacity: 1, labels: true, labelColor: '', labelSize: 11, labelBold: false,
    halo: true, haloColor: '#ffffff', haloWidth: 2, visible: true,
  }
}

// ---- Genes typed by the user ----

/** Terms of a typed gene query: separated by commas, semicolons, spaces or new lines. */
export const parseGeneQuery = (text: string) => [...new Set(text.split(/[\s,;]+/).map((t) => t.trim()).filter(Boolean))]

/**
 * The table's gene IDs matching the typed terms, case-insensitively; `*` matches any text (HOX*, *ORF*).
 * `missing`: terms that match no gene.
 */
export function matchGenes(terms: string[], ids: Iterable<string>): { found: string[]; missing: string[] } {
  const byLower = new Map<string, string>()
  for (const id of ids) { const k = id.toLowerCase(); if (!byLower.has(k)) byLower.set(k, id) }
  const found: string[] = []
  const seen = new Set<string>()
  const missing: string[] = []
  const add = (id: string) => { if (!seen.has(id)) { seen.add(id); found.push(id) } }
  terms.forEach((t) => {
    const lower = t.toLowerCase()
    if (lower.includes('*')) {
      const re = new RegExp(`^${lower.split('*').map((s) => s.replace(/[.+?^${}()|[\]\\]/g, '\\$&')).join('.*')}$`)
      const hits = [...byLower.entries()].filter(([k]) => re.test(k)).map(([, v]) => v)
      if (hits.length && lower.replace(/\*/g, '')) hits.forEach(add)
      else missing.push(t)
    } else {
      const hit = byLower.get(lower)
      if (hit) add(hit); else missing.push(t)
    }
  })
  return { found, missing }
}

// ---- Editing groups ----

/** Put `genes` in group `id`; a gene belongs to one group, so it leaves any other. */
export function addGenes(groups: HighlightGroup[], id: string, genes: string[]): HighlightGroup[] {
  const moving = new Set(genes)
  return groups.map((g) => {
    if (g.id === id) { const have = new Set(g.genes); return { ...g, genes: [...g.genes, ...genes.filter((x) => !have.has(x))] } }
    return g.genes.some((x) => moving.has(x)) ? { ...g, genes: g.genes.filter((x) => !moving.has(x)) } : g
  })
}
export const removeGene = (groups: HighlightGroup[], id: string, gene: string) =>
  groups.map((g) => (g.id === id ? { ...g, genes: g.genes.filter((x) => x !== gene) } : g))
export const updateGroup = (groups: HighlightGroup[], id: string, patch: Partial<HighlightGroup>) =>
  groups.map((g) => (g.id === id ? { ...g, ...patch } : g))
/** Every group recoloured from a palette, in order. */
export const recolourGroups = (groups: HighlightGroup[], palette: string[]) =>
  groups.map((g, i) => ({ ...g, color: palette[i % palette.length] }))

// ---- Drawing ----

export interface HighlightPoint { pointId: string; id: string; logfc: number; pvalue: number; negLog10p: number }

/** Gene ID → its visible group (null when it has none). */
export function groupOfGene(groups: HighlightGroup[]): Map<string, HighlightGroup> {
  const m = new Map<string, HighlightGroup>()
  groups.forEach((g) => { if (g.visible) g.genes.forEach((x) => { if (!m.has(x)) m.set(x, g) }) })
  return m
}

/**
 * A halo as a CSS text-shadow: copies of the text in the halo colour all around it, `width` px out.
 * Plotly draws it on screen; the image export turns it into a real outline (see textHaloToStroke).
 */
export function haloShadow(color: string, width: number): string {
  const n = 16
  return Array.from({ length: n }, (_, i) => {
    const a = (2 * Math.PI * i) / n
    return `${+(width * Math.cos(a)).toFixed(2)}px ${+(width * Math.sin(a)).toFixed(2)}px 0px ${color}`
  }).join(', ')
}

const esc = (s: string) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;')

/** One trace per visible group with genes in the table, drawn over the volcano (same trace type, so on top). */
export function highlightTraces(points: HighlightPoint[], h: Highlights, opts: { gl: boolean; selected?: Set<string>; selectColor?: string }) {
  const of = groupOfGene(h.groups)
  if (!of.size) return []
  const byGroup = new Map<string, HighlightPoint[]>()
  points.forEach((p) => { const g = of.get(p.id); if (g) byGroup.set(g.id, [...(byGroup.get(g.id) ?? []), p]) })
  return h.groups.filter((g) => byGroup.has(g.id)).map((g) => {
    const pts = byGroup.get(g.id)!
    const sel = opts.selected
    return {
      type: (opts.gl ? 'scattergl' : 'scatter') as 'scatter', mode: 'markers' as const, name: g.name, legendgroup: `highlight:${g.id}`,
      showlegend: h.options.legend, meta: OWN_COLOURS,
      x: pts.map((p) => p.logfc), y: pts.map((p) => p.negLog10p), customdata: pts.map((p) => p.pointId),
      text: pts.map((p) => `<b>${esc(p.id)}</b> · ${esc(g.name)}<br>log2FC ${p.logfc.toFixed(2)}<br>p ${p.pvalue.toExponential(2)}`),
      hoverinfo: 'text' as const,
      marker: {
        color: g.color, size: g.size, symbol: g.symbol, opacity: g.opacity,
        line: sel?.size
          ? { width: pts.map((p) => (sel.has(p.pointId) ? Math.max(2, g.outlineWidth) : g.outlineWidth)), color: pts.map((p) => (sel.has(p.pointId) ? opts.selectColor ?? '#f97316' : g.outline)) }
          : { width: g.outlineWidth, color: g.outline },
      },
    }
  })
}

/** Name of a label annotation (also the key of its moved position). */
export const labelName = (groupId: string, gene: string) => `highlight:${groupId}:${gene}`

/**
 * Gene-name labels of the groups that show them: one per gene (its most significant row), at most
 * MAX_LABELS. Labels sit up and outwards from their point and can be dragged (positions in `offsets`).
 */
export function highlightLabels(points: HighlightPoint[], h: Highlights): { annotations: Record<string, unknown>[]; dropped: number } {
  const of = groupOfGene(h.groups)
  const best = new Map<string, HighlightPoint>()
  points.forEach((p) => {
    const g = of.get(p.id)
    if (!g || !g.labels) return
    const prev = best.get(p.id)
    if (!prev || p.pvalue < prev.pvalue) best.set(p.id, p)
  })
  const all = [...best.values()].sort((a, b) => a.pvalue - b.pvalue)
  const shown = all.slice(0, MAX_LABELS)
  const { arrows, labelBox } = h.options
  const annotations = shown.map((p, i) => {
    const g = of.get(p.id)!
    const name = labelName(g.id, p.id)
    const moved = h.offsets[name]
    const side = p.logfc >= 0 ? 1 : -1
    return {
      name, x: p.logfc, y: p.negLog10p, xref: 'x', yref: 'y', text: g.labelBold ? `<b>${esc(p.id)}</b>` : esc(p.id),
      // Hidden arrows still place the label away from its point, and keep it draggable.
      showarrow: true, arrowhead: 0, arrowwidth: 1, arrowcolor: arrows ? (g.labelColor || g.color) : 'rgba(0,0,0,0)',
      standoff: g.size / 2, ax: moved?.ax ?? side * (18 + (i % 3) * 6), ay: moved?.ay ?? -(18 + (i % 4) * 9),
      font: { size: g.labelSize, ...(g.labelColor ? { color: g.labelColor } : {}), ...(g.halo && g.haloWidth > 0 ? { shadow: haloShadow(g.haloColor, g.haloWidth) } : {}) },
      ...(labelBox ? { bgcolor: 'rgba(255,255,255,0.85)', bordercolor: g.color, borderwidth: 1, borderpad: 2 } : {}),
    }
  })
  return { annotations, dropped: all.length - shown.length }
}

// ---- Kept for the session ----

const HEX = /^#[0-9a-f]{6}$/i
const num = (v: unknown, lo: number, hi: number, d: number) => (typeof v === 'number' && Number.isFinite(v) ? Math.min(hi, Math.max(lo, v)) : d)
const hex = (v: unknown, d: string) => (typeof v === 'string' && HEX.test(v) ? v.toLowerCase() : d)

/** Highlights read back from storage, with anything malformed replaced by defaults. */
export function sanitizeHighlights(v: unknown): Highlights {
  if (!v || typeof v !== 'object') return EMPTY_HIGHLIGHTS
  const o = v as Record<string, unknown>
  const groups: HighlightGroup[] = []
  if (Array.isArray(o.groups)) o.groups.slice(0, 50).forEach((raw) => {
    if (!raw || typeof raw !== 'object') return
    const r = raw as Record<string, unknown>
    const base = newGroup(groups)
    groups.push({
      id: typeof r.id === 'string' && r.id && !groups.some((g) => g.id === r.id) ? r.id.slice(0, 40) : base.id,
      name: typeof r.name === 'string' && r.name.trim() ? r.name.slice(0, 80) : base.name,
      genes: Array.isArray(r.genes) ? [...new Set(r.genes.filter((x): x is string => typeof x === 'string' && !!x))].slice(0, 20000) : [],
      color: hex(r.color, base.color), outline: hex(r.outline, base.outline), outlineWidth: num(r.outlineWidth, 0, 6, base.outlineWidth),
      size: num(r.size, 3, 30, base.size), symbol: HIGHLIGHT_SYMBOLS.some((s) => s.value === r.symbol) ? r.symbol as HighlightSymbol : base.symbol,
      opacity: num(r.opacity, 0.1, 1, base.opacity), labels: typeof r.labels === 'boolean' ? r.labels : base.labels,
      labelColor: r.labelColor === '' ? '' : hex(r.labelColor, ''), labelSize: num(r.labelSize, 6, 28, base.labelSize),
      labelBold: r.labelBold === true, halo: typeof r.halo === 'boolean' ? r.halo : base.halo, haloColor: hex(r.haloColor, base.haloColor), haloWidth: num(r.haloWidth, 0.5, 8, base.haloWidth),
      visible: r.visible !== false,
    })
  })
  const op = (o.options && typeof o.options === 'object' ? o.options : {}) as Record<string, unknown>
  const options: HighlightOptions = {
    othersOpacity: num(op.othersOpacity, 0.05, 1, DEFAULT_OPTIONS.othersOpacity),
    legend: typeof op.legend === 'boolean' ? op.legend : DEFAULT_OPTIONS.legend,
    arrows: typeof op.arrows === 'boolean' ? op.arrows : DEFAULT_OPTIONS.arrows,
    labelBox: op.labelBox === true,
  }
  const offsets: Highlights['offsets'] = {}
  if (o.offsets && typeof o.offsets === 'object') Object.entries(o.offsets as Record<string, unknown>).slice(0, 5000).forEach(([k, x]) => {
    const p = x as { ax?: unknown; ay?: unknown } | null
    if (p && typeof p.ax === 'number' && typeof p.ay === 'number' && Number.isFinite(p.ax) && Number.isFinite(p.ay)) offsets[k] = { ax: p.ax, ay: p.ay }
  })
  return { groups, options, offsets }
}
