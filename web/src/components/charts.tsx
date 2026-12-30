import Plotly from 'plotly.js-dist-min'
import { useEffect, useMemo, useRef, useState } from 'react'
import { DataSet } from 'vis-data/peer'
import { Network } from 'vis-network/peer'
import 'vis-network/styles/vis-network.css'
import { DEFAULT_STYLE, bundlingOn, separateBoxes, visOptions, type NetworkStyle } from '../lib/networkStyle'
import { MAX_BUNDLE_EDGES, blendPath, bundleEdges, pathData, tracePath, type BundlePath } from '../lib/edgeBundling'
import { BrushModes, pointInPolygon, useBrush, type BrushMode } from '../lib/brush'
import { categorical, usePaletteMode, type PaletteMode } from '../lib/palette'
import { ExportImageButton } from './ExportImage'
import { ChartTextButton } from './ChartTextControls'
import { ChartColorButton } from './ChartColorControls'
import { applyChartColours, colourRoles, setChartColours, useChartColours, type ChartColours } from '../lib/chartColors'
import { applyChartLabels, applyChartText, applyDataText, chartLabels, getChartText, NO_LABELS, useChartText, type ChartLabels } from '../lib/chartText'
import { LIGHT, openImageExport, textHaloToStroke, type ImageSource, type RenderOptions } from '../lib/imageExport'
import { plotlySafeDeep } from '../lib/format'

type PlotData = Partial<Plotly.PlotData>[]

function themeLayout(pm: PaletteMode = 'flame'): Partial<Plotly.Layout> {
  const css = getComputedStyle(document.documentElement)
  const fg = css.getPropertyValue('--default-color').trim() || '#3f3f46'
  const grid = css.getPropertyValue('--border-color').trim() || '#e4e4e7'
  return {
    paper_bgcolor: 'rgba(0,0,0,0)',
    plot_bgcolor: 'rgba(0,0,0,0)',
    font: { family: 'Inter, system-ui, sans-serif', size: 12, color: fg },
    xaxis: { gridcolor: grid, zerolinecolor: grid },
    yaxis: { gridcolor: grid, zerolinecolor: grid },
    hoverlabel: { font: { family: 'Inter, system-ui, sans-serif' } },
    colorway: categorical(pm),
  }
}

export interface PlotHandle {
  /** Open the export dialog for this chart. */
  exportImage: (name?: string) => void
}

type Gd = HTMLElement & { data: Record<string, unknown>[]; layout: Record<string, unknown>; _fullData?: Record<string, unknown>[]; _fullLayout?: Record<string, unknown> }

/** Shapes and annotations whose `name` starts with "legend" belong to a hand-drawn legend. */
const isLegendItem = (x: unknown) => String((x as { name?: string })?.name ?? '').startsWith('legend')

function plotHasLegend(gd: Gd) {
  const full = gd._fullData ?? []
  return !!gd._fullLayout?.showlegend || full.some((t) => t.showscale || (t.marker as { showscale?: boolean } | undefined)?.showscale)
    || ((gd.layout.shapes as unknown[] | undefined) ?? []).some(isLegendItem)
}

/** The chart as an export figure: background, light text on white, legend on/off. */
function exportFigure(gd: Gd, o: RenderOptions) {
  const data = JSON.parse(JSON.stringify(gd.data)) as Record<string, unknown>[]
  const layout = JSON.parse(JSON.stringify(gd.layout)) as Record<string, unknown>
  delete layout.selections // the drag rectangle / lasso outline
  layout.paper_bgcolor = o.background ?? 'rgba(0,0,0,0)'
  layout.plot_bgcolor = 'rgba(0,0,0,0)'
  if (o.light) {
    layout.font = { ...(layout.font as object), color: LIGHT.text }
    Object.keys(layout).filter((k) => /^[xy]axis\d*$/.test(k)).forEach((k) => {
      layout[k] = { ...(layout[k] as object), gridcolor: LIGHT.grid, zerolinecolor: LIGHT.grid, linecolor: LIGHT.grid }
    })
  }
  if (o.width) layout.width = o.width
  if (o.height) {
    layout.height = o.height
    // Hand-drawn legends and short colour bars are placed in fractions of the plot height: keep their size in pixels.
    const was = (gd._fullLayout?._size as { h?: number } | undefined)?.h ?? 0, now = was + o.height - gd.clientHeight
    if (was > 0 && now > 0) {
      const r = was / now, y = (v: number) => 1 - (1 - v) * r
      for (const x of [...(Array.isArray(layout.shapes) ? layout.shapes : []), ...(Array.isArray(layout.annotations) ? layout.annotations : [])] as Record<string, unknown>[]) {
        if (!isLegendItem(x) || x.yref !== 'paper') continue
        for (const k of ['y', 'yanchor']) if (typeof x[k] === 'number') x[k] = y(x[k] as number)
      }
      data.forEach((t) => { for (const c of [t.colorbar, (t.marker as Record<string, unknown> | undefined)?.colorbar] as (Record<string, unknown> | undefined)[]) if (c && typeof c.len === 'number' && c.len < 1) c.len = Math.min(1, c.len * r) })
    }
  }
  if (!o.legend) {
    layout.showlegend = false
    data.forEach((t) => { t.showscale = false; if (t.marker) (t.marker as Record<string, unknown>).showscale = false })
    if (Array.isArray(layout.shapes)) layout.shapes = layout.shapes.filter((x) => !isLegendItem(x))
    if (Array.isArray(layout.annotations)) layout.annotations = layout.annotations.filter((x) => !isLegendItem(x))
  }
  return { data, layout }
}

/** Export source for a Plotly chart element. */
export function plotSource(el: HTMLElement, name: string, selectable: boolean): ImageSource {
  const gd = el as Gd
  return {
    name,
    size: () => ({ w: gd.clientWidth, h: gd.clientHeight }),
    features: { legend: plotHasLegend(gd), selection: selectable, resize: true },
    svg: async (o) => {
      const url = await Plotly.toImage(exportFigure(gd, o) as never, { format: 'svg', width: o.width ?? gd.clientWidth, height: o.height ?? gd.clientHeight })
      return textHaloToStroke(decodeURIComponent(url.replace(/^data:image\/svg\+xml,/, '')))
    },
  }
}

/**
 * Plotly chart. `onSelect` receives the customdata of clicked or lasso/box
 * selected points (we put item ids in customdata).
 */
export function Plot({
  data,
  layout,
  onSelect,
  onPointClick,
  height = 480,
  handleRef,
  dragmode,
  onShapesMoved,
  onAnnotationsMoved,
  exportName = 'flame_plot',
  tools = true,
  textButton = true,
  colorButton = true,
  colorKey,
  title,
}: {
  data: PlotData
  layout?: Partial<Plotly.Layout>
  onSelect?: (ids: string[], additive: boolean) => void
  /** When set, a plain click on a point calls this instead of onSelect (Shift/Ctrl-click still adds to the selection). */
  onPointClick?: (id: string) => void
  height?: number
  handleRef?: { current: PlotHandle | null }
  dragmode?: 'zoom' | 'select' | 'lasso' | 'pan'
  /** Makes layout shapes draggable; receives Plotly's relayout update (e.g. "shapes[0].y0"). */
  onShapesMoved?: (update: Record<string, number>) => void
  /** Makes annotations draggable; receives the new offsets (ax, ay in px) of the moved ones, by annotation `name`. */
  onAnnotationsMoved?: (moved: { name: string; ax: number; ay: number }[]) => void
  /** Default file name when the chart is saved as an image. */
  exportName?: string
  /** false: no box/lasso/zoom/pan controls — the chart is only clicked (e.g. a bar chart of genes). */
  tools?: boolean
  /** false: no "Aa Text" button (the page has its own text controls); the text style still applies. */
  textButton?: boolean
  /** Default title drawn in the figure (and its exported image); a title written under "Aa Text" replaces it. */
  title?: string
  /** false: no "Colours" button (the colours of every series and colour scale, chosen by the user). */
  colorButton?: boolean
  /** Where the chosen colours are kept (default: the export name), e.g. one key for the plots of every gene. */
  colorKey?: string
}) {
  const ref = useRef<HTMLDivElement>(null)
  const text = useChartText()
  // Title and axis titles written for this chart (kept for the session for charts with their own export name).
  const labelKey = exportName !== 'flame_plot' ? `flame-chart-labels:${exportName}` : null
  const [labels, setLabelsState] = useState<ChartLabels>(() => {
    try { const v = labelKey ? JSON.parse(sessionStorage.getItem(labelKey) ?? 'null') : null; return v ? { ...NO_LABELS, ...v } : NO_LABELS } catch { return NO_LABELS }
  })
  const setLabels = (l: ChartLabels) => { setLabelsState(l); try { if (labelKey) sessionStorage.setItem(labelKey, JSON.stringify(l)) } catch { /* storage unavailable */ } }
  // Colours chosen for this chart (kept in this browser for charts with their own export name).
  const colourKey = colorKey ?? (exportName !== 'flame_plot' ? exportName : '')
  const kept = useChartColours(colourKey)
  const [ownColours, setOwnColours] = useState<ChartColours>({})
  const colours = colourKey ? kept : ownColours
  const setColours = (c: ChartColours) => (colourKey ? setChartColours(colourKey, c) : setOwnColours(c))
  const selectRef = useRef(onSelect)
  selectRef.current = onSelect
  const clickRef = useRef(onPointClick)
  clickRef.current = onPointClick
  const shapesRef = useRef(onShapesMoved)
  shapesRef.current = onShapesMoved
  const annRef = useRef(onAnnotationsMoved)
  annRef.current = onAnnotationsMoved
  const nameRef = useRef(exportName)
  nameRef.current = exportName
  // Box / lasso selection works on point-like traces (scatter, bar, box, histogram).
  const selectable = !!onSelect && data.some((t) => ['scatter', 'scattergl', 'bar', 'box', 'histogram', 'violin', undefined].includes((t as { type?: string }).type)
    && !((t as { mode?: string }).mode ?? '').startsWith('lines') || (t as { mode?: string }).mode === 'lines+markers')
  const initial = dragmode ?? (selectable ? 'select' : 'zoom')
  const [mode, setMode] = useState<'zoom' | 'select' | 'lasso' | 'pan'>(initial)
  useEffect(() => setMode(initial), [initial])
  // Plotly.react() (e.g. when the selection highlight changes) clears the
  // drag-selection and emits an empty "selected" event; ignore events we cause.
  const redrawing = useRef(false)
  const cb = usePaletteMode()
  const roles = useMemo(() => colourRoles(data as Record<string, unknown>[],
    ((layout as { colorway?: string[] } | undefined)?.colorway ?? categorical(cb)) as string[]), [data, layout, cb])

  useEffect(() => {
    const el = ref.current
    if (!el) return
    const base = themeLayout(cb)
    const colorway = ((layout as { colorway?: string[] } | undefined)?.colorway ?? base.colorway) as string[]
    const recoloured = applyChartColours(data as Record<string, unknown>[], (layout ?? {}) as Record<string, unknown>, colours, colorway)
    const own: Record<string, unknown> = {
      ...base,
      height,
      margin: { l: 60, r: 20, t: 20, b: 50 },
      dragmode: tools ? mode : false,
      ...recoloured.layout,
      xaxis: { ...base.xaxis, ...(layout?.xaxis ?? {}) },
      yaxis: { ...base.yaxis, ...(layout?.yaxis ?? {}) },
    }
    if (title) {
      // Extra room on top, so the plotting area keeps the size the view asked for.
      const m = (own.margin ?? {}) as Plotly.Margin
      own.margin = { ...m, t: (m.t ?? 20) + 36 }
      own.height = height + 36
      own.title = { text: title, x: 0, xref: 'container', xanchor: 'left', y: 1, yref: 'container', yanchor: 'top', pad: { t: 10, l: 12 }, font: { size: 15 } }
    }
    // The text style of all charts (font, title, axis, tick and legend text) over the chart's own.
    const styled = applyChartText(own, text) as Record<string, unknown>
    const merged = applyChartLabels(styled, labels, text) as Partial<Plotly.Layout>
    redrawing.current = true
    Promise.resolve(
      Plotly.react(el, plotlySafeDeep(applyDataText(recoloured.data, text)) as Plotly.Data[], plotlySafeDeep(merged), {
        responsive: true,
        displaylogo: false,
        ...(tools ? {} : { displayModeBar: false }),
        ...(onShapesMoved || onAnnotationsMoved ? { edits: { ...(onShapesMoved ? { shapePosition: true } : {}), ...(onAnnotationsMoved ? { annotationTail: true } : {}) } } : {}),
        modeBarButtonsToRemove: ['toImage'],
      }),
    ).finally(() => setTimeout(() => (redrawing.current = false), 50))
    const gd = el as unknown as Plotly.PlotlyHTMLElement
    const pick = (ev: Plotly.PlotMouseEvent | Plotly.PlotSelectionEvent | undefined) =>
      (ev?.points ?? []).map((p) => String((p as { customdata?: unknown }).customdata ?? '')).filter(Boolean)
    gd.removeAllListeners?.('plotly_click')
    gd.removeAllListeners?.('plotly_selected')
    gd.removeAllListeners?.('plotly_relayout')
    ;(gd.on as unknown as (event: string, cb: (ev: Record<string, unknown>) => void) => void).call(gd, 'plotly_relayout', (ev: Record<string, unknown>) => {
      const moved = Object.fromEntries(Object.entries(ev).filter(([k, v]) => k.startsWith('shapes[') && typeof v === 'number')) as Record<string, number>
      if (Object.keys(moved).length) shapesRef.current?.(moved)
      // A dragged label: annotations[i].ax / .ay, named by the chart's own annotation `name`.
      const anns = ((gd as unknown as Gd).layout.annotations ?? []) as { name?: string; ax?: number; ay?: number }[]
      const idx = new Set(Object.keys(ev).map((k) => k.match(/^annotations\[(\d+)\]\.a[xy]$/)?.[1]).filter((x): x is string => !!x).map(Number))
      const movedAnns = [...idx].map((i) => anns[i]).filter((a) => a?.name && typeof a.ax === 'number' && typeof a.ay === 'number')
        .map((a) => ({ name: a.name!, ax: a.ax!, ay: a.ay! }))
      if (movedAnns.length) annRef.current?.(movedAnns)
    })
    gd.on('plotly_click', (ev: Plotly.PlotMouseEvent) => {
      const native = (ev as unknown as { event?: MouseEvent }).event
      const additive = !!(native && (native.shiftKey || native.metaKey || native.ctrlKey))
      const ids = pick(ev)
      if (clickRef.current && !additive) { if (ids[0]) clickRef.current(ids[0]); return }
      selectRef.current?.(ids, additive)
    })
    gd.on('plotly_selected', (ev: Plotly.PlotSelectionEvent) => {
      const ids = pick(ev)
      if (redrawing.current || !ids.length) return
      selectRef.current?.(ids, false)
    })
    if (handleRef) {
      handleRef.current = { exportImage: (name) => openImageExport(plotSource(el, name ?? nameRef.current, !!selectRef.current)) }
    }
  }, [data, layout, height, mode, handleRef, cb, tools, text, labels, title, colours])

  useEffect(() => {
    const el = ref.current
    return () => {
      if (el) Plotly.purge(el)
    }
  }, [])

  return (
    <>
      <div className="plot-tools">
        {selectable && tools && (
          <div className="plot-modes" role="radiogroup" aria-label="Mouse mode">
            {([['select', '▭ Box select'], ['lasso', '◌ Lasso'], ['zoom', '⌕ Zoom'], ['pan', '✥ Pan']] as const).map(([m, l]) => (
              <button key={m} type="button" role="radio" aria-checked={mode === m} className={mode === m ? 'on' : ''} onClick={() => setMode(m)}
                title={m === 'select' || m === 'lasso' ? 'Drag to select (Shift-click adds single items); double-click to clear' : m === 'zoom' ? 'Drag to zoom; double-click to reset' : 'Drag to move'}>{l}</button>
            ))}
          </div>
        )}
        {colorButton && <ChartColorButton roles={roles} colours={colours} setColours={setColours} />}
        {textButton && <ChartTextButton labels={labels} setLabels={setLabels} own={chartLabels((layout ?? {}) as Record<string, unknown>)} />}
        <ExportImageButton source={() => (ref.current ? plotSource(ref.current, exportName, !!onSelect) : null)} />
      </div>
      {/* reserve the plot height so following content never slides under the chart */}
      <div ref={ref} className="plot" style={{ minHeight: height }} />
    </>
  )
}

export interface NetworkHandle {
  toPng: (filename: string) => void
  fit: () => void
  /** vis-network clustering: collapse hubs or leaf nodes into cluster nodes, or open them again. */
  clusterHubs: () => number
  clusterOutliers: () => number
  openClusters: () => void
  /** Start or stop the physics simulation. */
  setPhysicsRunning: (on: boolean) => void
  /** Open the export dialog for this network. */
  exportImage: (name?: string) => void
}

// vis-network internals used to redraw a network as SVG.
interface VisNode { id: string; x: number; y: number; selected?: boolean; labelModule?: { size?: { left: number; top: number; width: number; height: number } }; options: { shape: string; size: number; label?: string; hidden?: boolean; borderWidth?: number;
  color: { background: string; border: string; highlight?: { border?: string } }; font: { color: string; size: number; face?: string; strokeWidth?: number; strokeColor?: string; vadjust?: number } } }
interface VisEdge { id: string; from: VisNode; to: VisNode; selected?: boolean; hover?: boolean; options: { width: number; hidden?: boolean; dashes?: boolean | number[]; color: { color?: string; highlight?: string; opacity?: number; inherit?: string | boolean } };
  // Cubic Bézier edges return their two control points.
  edgeType?: { via?: { x: number; y: number }; _getViaCoordinates?: () => { x?: number; y?: number } | { x: number; y: number }[] } }

const LABEL_INSIDE = new Set(['box', 'circle', 'ellipse', 'database', 'text'])
/** Height (px) of the title band drawn above a network in its exported image. */
const TITLE_BAND = 40
/** One key of a network's legend: a kind of node (dot) or of link (line). */
export interface NetworkLegendItem { label: string; color: string; kind: 'node' | 'link' }
/** Text size of a network's legend in its exported image (the Legend size of "Aa Text"). */
const legendFont = () => getChartText().legend.size || 13
/** Where each legend key goes in a figure `w` px wide (x of its mark and its row): rows wrap, with an estimate of the text width. */
export function legendSlots(legend: NetworkLegendItem[], w = Infinity, fontSize = legendFont()) {
  let x = 12, row = 0
  const slots = legend.map((it) => {
    const need = 22 + it.label.length * fontSize * 0.55 + 18
    if (x > 12 && x + need > w) { x = 12; row++ }
    const at = { x, row }
    x += need
    return at
  })
  return { slots, row: Math.max(28, fontSize * 1.7), rows: row + 1 }
}
/** Height of the bands above a network in its exported image: title and legend. */
const headerBand = (w: number, title?: string, legend?: NetworkLegendItem[]) => {
  const l = legend?.length ? legendSlots(legend, w) : null
  return (title ? TITLE_BAND : 0) + (l ? l.rows * l.row : 0)
}
/** Size of a network's exported image at 1×: the network plus the title and legend bands when it has them. */
export const networkExportSize = (el: HTMLElement | null, title?: string, legend?: NetworkLegendItem[]) => ({ w: el?.clientWidth ?? 0, h: (el?.clientHeight ?? 0) + headerBand(el?.clientWidth || Infinity, title, legend) })

/** Rebuild a vis-network as SVG markup from its node and edge positions; `bundle` gives an edge's bundled path. */
export function networkSvg(net: Network, el: HTMLElement, o: RenderOptions, w: number, h: number, title?: string,
  bundle?: (e: VisEdge) => { d: string; opacity: number } | null, legend?: NetworkLegendItem[], bold = false) {
  const body = (net as unknown as { body: { nodes: Record<string, VisNode>; edges: Record<string, VisEdge>; nodeIndices: string[]; edgeIndices: string[] } }).body
  const nodes = body.nodeIndices.map((id) => body.nodes[id]).filter((n) => n && !n.options.hidden)
  const edges = body.edgeIndices.map((id) => body.edges[id]).filter((e) => e && !e.options.hidden && e.from && e.to)
  const e2 = (s: string) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;')
  let vb: { x: number; y: number; w: number; h: number }
  if (o.area === 'view') {
    const a = net.DOMtoCanvas({ x: 0, y: 0 }), b = net.DOMtoCanvas({ x: el.clientWidth, y: el.clientHeight })
    vb = { x: a.x, y: a.y, w: b.x - a.x, h: b.y - a.y }
  } else {
    let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity
    nodes.forEach((n) => {
      const bb = net.getBoundingBox(n.id)
      x0 = Math.min(x0, bb.left); x1 = Math.max(x1, bb.right); y0 = Math.min(y0, bb.top); y1 = Math.max(y1, bb.bottom)
      const ls = n.options.label ? n.labelModule?.size : undefined // where vis drew the label
      if (ls && ls.width) { x0 = Math.min(x0, ls.left); x1 = Math.max(x1, ls.left + ls.width); y0 = Math.min(y0, ls.top); y1 = Math.max(y1, ls.top + ls.height) }
    })
    if (!isFinite(x0)) { x0 = 0; y0 = 0; x1 = w; y1 = h }
    const pad = 20
    vb = { x: x0 - pad, y: y0 - pad, w: x1 - x0 + 2 * pad, h: y1 - y0 + 2 * pad }
  }
  const textColor = (c: string) => (o.light ? LIGHT.heading : c)
  // Title: extra room above the network, in canvas units (k = canvas units per output pixel).
  const k = Math.max(vb.w / w, vb.h / h)
  const band = headerBand(w, title, legend), legendStyle = getChartText().legend, family = (getChartText().family || 'Inter, system-ui, sans-serif').replace(/"/g, "'")
  // As wide as the figure, so that the title and the legend rows fit above a narrow network.
  if (band) { const W = Math.max(vb.w, w * k); vb = { x: vb.x - (W - vb.w) / 2, y: vb.y - band * k, w: W, h: vb.h + band * k } }
  const out: string[] = []
  out.push(`<svg xmlns="http://www.w3.org/2000/svg" width="${w}" height="${h + band}" viewBox="${vb.x} ${vb.y} ${vb.w} ${vb.h}" preserveAspectRatio="xMidYMid meet" font-family="${family}">`)
  if (o.background) out.push(`<rect x="${vb.x - vb.w}" y="${vb.y - vb.h}" width="${vb.w * 3}" height="${vb.h * 3}" fill="${e2(o.background)}"/>`)
  if (title) out.push(`<text x="${vb.x + 12 * k}" y="${vb.y + 26 * k}" font-size="${16 * k}" font-weight="700" fill="${e2(textColor(themeColors().fg))}">${e2(title)}</text>`)
  if (legend?.length) {
    const l = legendSlots(legend, w)
    l.slots.forEach((slot, i) => {
      const it = legend[i], x = vb.x + slot.x * k, cy = vb.y + ((title ? TITLE_BAND : 0) + (slot.row + 0.5) * l.row) * k
      out.push(it.kind === 'node'
        ? `<circle cx="${x + 7 * k}" cy="${cy}" r="${7 * k}" fill="${e2(it.color)}"/>`
        : `<line x1="${x}" y1="${cy}" x2="${x + 14 * k}" y2="${cy}" stroke="${e2(it.color)}" stroke-width="${3 * k}"/>`)
      out.push(`<text x="${x + 22 * k}" y="${cy}" font-size="${legendFont() * k}"${legendStyle.bold ? ' font-weight="700"' : ''} dominant-baseline="central" fill="${e2(textColor(themeColors().fg))}">${e2(it.label)}</text>`)
    })
  }
  out.push('<g fill="none" stroke-linecap="round">')
  edges.forEach((e) => {
    const c = e.options.color
    const color = e.selected && c.highlight ? c.highlight : (c.inherit && !c.color ? e.from.options.color.border : c.color) ?? '#9ca3af'
    const dash = e.options.dashes, da = dash ? ` stroke-dasharray="${Array.isArray(dash) ? dash.join(' ') : '5 5'}"` : ''
    const b = bundle?.(e)
    if (b) { out.push(`<path d="${b.d}" stroke="${e2(color)}" stroke-width="${e.options.width ?? 1}" stroke-opacity="${b.opacity}"${da}/>`); return }
    let via: { x?: number; y?: number } | { x: number; y: number }[] | undefined
    try { via = e.edgeType?.via ?? e.edgeType?._getViaCoordinates?.() } catch { via = undefined }
    const d = Array.isArray(via) && via.length === 2 ? `M${e.from.x},${e.from.y} C${via[0].x},${via[0].y} ${via[1].x},${via[1].y} ${e.to.x},${e.to.y}`
      : via && !Array.isArray(via) && via.x !== undefined && via.y !== undefined
        ? `M${e.from.x},${e.from.y} Q${via.x},${via.y} ${e.to.x},${e.to.y}` : `M${e.from.x},${e.from.y} L${e.to.x},${e.to.y}`
    // Dashed edges: vis draws `true` as 5 on, 5 off (canvas units, as here).
    out.push(`<path d="${d}" stroke="${e2(color)}" stroke-width="${e.options.width ?? 1}" stroke-opacity="${c.opacity ?? 1}"${da}/>`)
  })
  out.push('</g><g>')
  nodes.forEach((n) => {
    const { shape, size, color } = n.options
    const stroke = n.selected && color.highlight?.border ? color.highlight.border : color.border
    const sw = n.selected ? 3 : (n.options.borderWidth ?? 1)
    const paint = `fill="${e2(color.background)}" stroke="${e2(stroke)}" stroke-width="${sw}"`
    const bb = net.getBoundingBox(n.id)
    if (LABEL_INSIDE.has(shape) && shape !== 'circle') {
      if (shape !== 'text') out.push(`<rect x="${bb.left}" y="${bb.top}" width="${bb.right - bb.left}" height="${bb.bottom - bb.top}" rx="${shape === 'box' ? 4 : (bb.bottom - bb.top) / 2}" ${paint}/>`)
    } else if (shape === 'square') {
      out.push(`<rect x="${n.x - size}" y="${n.y - size}" width="${size * 2}" height="${size * 2}" ${paint}/>`)
    } else if (shape === 'diamond') {
      out.push(`<polygon points="${n.x},${n.y - size} ${n.x + size},${n.y} ${n.x},${n.y + size} ${n.x - size},${n.y}" ${paint}/>`)
    } else if (shape === 'triangle' || shape === 'triangleDown') {
      const k = shape === 'triangle' ? 1 : -1
      out.push(`<polygon points="${n.x},${n.y - k * size} ${n.x + size},${n.y + k * size * 0.6} ${n.x - size},${n.y + k * size * 0.6}" ${paint}/>`)
    } else if (shape === 'hexagon' || shape === 'star') {
      const k = shape === 'hexagon' ? 6 : 10
      const pts = Array.from({ length: k }, (_, i) => {
        const a = (Math.PI * 2 * i) / k - Math.PI / 2
        const rr = shape === 'star' && i % 2 ? size * 0.45 : size
        return `${n.x + rr * Math.cos(a)},${n.y + rr * Math.sin(a)}`
      }).join(' ')
      out.push(`<polygon points="${pts}" ${paint}/>`)
    } else {
      const r = shape === 'circle' ? (bb.right - bb.left) / 2 : size
      out.push(`<circle cx="${n.x}" cy="${n.y}" r="${r}" ${paint}/>`)
    }
    if (n.options.label) {
      const f = n.options.font
      // Names lifted into the node (style "inside") are drawn at its centre, like the shapes that hold their name.
      const inside = LABEL_INSIDE.has(shape) || (f.vadjust ?? 0) < 0
      const ls = n.labelModule?.size
      const y = inside ? n.y : ls && ls.height ? ls.top + f.size * 0.6 : bb.bottom + f.size * 0.9
      const outline = f.strokeWidth ? ` stroke="${e2(o.light ? '#ffffff' : f.strokeColor ?? '#ffffff')}" stroke-width="${f.strokeWidth}" paint-order="stroke"` : ''
      const name = bold ? n.options.label.replace(/^<b>|<\/b>$/g, '').replace(/&lt;/g, '<').replace(/&amp;/g, '&') : n.options.label
      name.split('\n').forEach((line, i, all) => {
        out.push(`<text x="${n.x}" y="${y + (i - (inside ? (all.length - 1) / 2 : 0)) * f.size * 1.15}" font-size="${f.size}"${bold ? ' font-weight="700"' : ''} fill="${e2(textColor(f.color))}" text-anchor="middle" dominant-baseline="central"${outline}>${e2(line)}</text>`)
      })
    }
  })
  out.push('</g></svg>')
  return out.join('')
}

export interface GraphNode {
  id: string
  label: string
  title?: string
  color?: string
  shape?: string
  x?: number
  y?: number
  size?: number
  /** Level in the hierarchical layout (0 at the top); used only by that layout. */
  level?: number
}
export interface GraphEdge {
  id: string | number
  from: string
  to: string
  width?: number
  /** Edge weight; used for width when the style scales edges by weight. */
  value?: number
  title?: string
  color?: string
  /** Per-edge curve (vis-network `smooth`), e.g. to draw parallel edges of a multi-edge network. */
  smooth?: false | { enabled: boolean; type: string; roundness: number }
}

const themeColors = () => {
  const css = getComputedStyle(document.documentElement)
  return { fg: css.getPropertyValue('--heading-color').trim() || '#18181b', bg: css.getPropertyValue('--surface-color').trim() || '#ffffff' }
}

/**
 * Node/edge records for vis-network under a style; `positions` keeps the current layout. With
 * `bundled`, edges are straight and invisible (Flame draws their bundles); self-loops stay as they are.
 */
function graphData(nodes: GraphNode[], edges: GraphEdge[], style: NetworkStyle, positions?: Record<string, { x: number; y: number }> | null, bundled = false) {
  const degree = new Map<string, number>()
  edges.forEach((e) => { degree.set(e.from, (degree.get(e.from) ?? 0) + 1); degree.set(e.to, (degree.get(e.to) ?? 0) + 1) })
  const useCoords = style.engine === 'precomputed' || (style.engine !== 'hierarchical')
  // Names inside the nodes: vis-network draws a node's name under it (top of the text at radius + half a line + 4 px
  // below the centre, "hanging" baseline), so lift it by that plus half the height of the letters.
  // Sized by links, the radius follows vis-network's linear scaling between the style's min and max.
  const degs = nodes.map((nd) => degree.get(nd.id) ?? 0), dMin = Math.min(...degs), dMax = Math.max(...degs)
  const radius = (nd: GraphNode) => style.sizeBy === 'degree'
    ? style.nodeSize * 0.6 + (dMax > dMin ? ((degree.get(nd.id) ?? 0) - dMin) / (dMax - dMin) : 0.5) * style.nodeSize * 2
    : nd.size ?? style.nodeSize
  // vis-network renders string titles as text (no HTML), which keeps external names inert.
  const n = nodes.map((nd) => {
    const p = positions?.[nd.id]
    const out: Record<string, unknown> = {
      id: nd.id, label: style.labels ? (style.labelBold ? `<b>${nd.label.replace(/&/g, '&amp;').replace(/</g, '&lt;')}</b>` : nd.label) : undefined, title: nd.title ? String(nd.title) : nd.label, color: nd.color,
      shape: style.shape === 'auto' ? nd.shape ?? 'dot' : style.shape,
    }
    if (style.sizeBy === 'degree') out.value = degree.get(nd.id) ?? 0
    else if (nd.size) out.size = nd.size
    if (style.engine === 'hierarchical' && nd.level !== undefined) out.level = nd.level
    if (style.labelPlace === 'inside' && style.labels && !LABEL_INSIDE.has(out.shape as string)) out.font = { vadjust: -(radius(nd) + 4 + style.labelSize * 0.85) }
    if (p) { out.x = p.x; out.y = p.y } else if (useCoords && nd.x !== undefined && nd.y !== undefined && style.engine !== 'hierarchical') { out.x = nd.x; out.y = nd.y }
    return out
  })
  const e = edges.map((ed) => {
    const out: Record<string, unknown> = { id: ed.id, from: ed.from, to: ed.to, title: ed.title ? String(ed.title) : undefined }
    if (ed.color) out.color = { color: ed.color, highlight: '#f97316', hover: '#8b5cf6', opacity: style.edgeOpacity }
    if (style.edgeWidth === 'weight' && ed.value !== undefined) out.value = ed.value
    else if (style.edgeWidth === 'auto' && ed.width) out.width = ed.width
    else out.width = 1
    if (ed.smooth !== undefined) out.smooth = ed.smooth
    if (bundled && ed.from !== ed.to) { out.smooth = false; out.color = { ...(out.color as object ?? {}), opacity: 0 } }
    else if (bundled) out.color = { ...(out.color as object ?? {}), opacity: style.edgeOpacity }
    return out
  })
  return { nodes: new DataSet(n as never[]), edges: new DataSet(e as never[]) }
}

/**
 * vis-network graph. Layout comes from precomputed coordinates or from one of
 * vis-network's engines (physics solvers or hierarchical), per `style`.
 * Style changes are applied in place; the current layout is kept unless the
 * layout engine changes.
 */
export function NetworkGraph({
  nodes,
  edges,
  selected,
  onSelect,
  height = 560,
  handleRef,
  style = DEFAULT_STYLE,
  exportName = 'flame_network',
  title,
  legend,
}: {
  nodes: GraphNode[]
  edges: GraphEdge[]
  selected?: string[]
  onSelect?: (ids: string[], additive: boolean) => void
  height?: number
  handleRef?: { current: NetworkHandle | null }
  style?: NetworkStyle
  /** Default file name when the network is saved as an image. */
  exportName?: string
  /** Title shown above the network and drawn into its exported image. */
  title?: string
  /** Legend shown above the network and drawn into its exported image. */
  legend?: NetworkLegendItem[]
}) {
  const ref = useRef<HTMLDivElement>(null)
  const titleRef = useRef(title)
  titleRef.current = title
  const legendRef = useRef(legend)
  legendRef.current = legend
  const netRef = useRef<Network | null>(null)
  const selectRef = useRef(onSelect)
  selectRef.current = onSelect
  const styleRef = useRef(style)
  const engineRef = useRef(style.engine)
  const nameRef = useRef(exportName)
  nameRef.current = exportName
  // Edge bundling: the bundled shapes for the current layout, recomputed once the nodes stop moving.
  const edgeCount = useRef(edges.length)
  edgeCount.current = edges.length
  const bundleRef = useRef<{ paths: Map<string, BundlePath>; ends: Map<string, [number, number, number, number]> } | null>(null)
  const bundleTimer = useRef<ReturnType<typeof setTimeout> | null>(null)
  const isBundled = () => bundlingOn(styleRef.current, edgeCount.current, MAX_BUNDLE_EDGES)
  /** Shown edges between two different nodes (self-loops are left to vis-network). */
  const visEdges = (net: Network) => {
    const body = (net as unknown as { body: { edges: Record<string, VisEdge>; edgeIndices: string[] } }).body
    return body.edgeIndices.map((id) => body.edges[id]).filter((e) => e && !e.options.hidden && e.from && e.to && e.from !== e.to)
  }
  /** The edge's bundle, if it was computed with its nodes where they are now. */
  const freshPath = (e: VisEdge): BundlePath | null => {
    const b = bundleRef.current, id = String(e.id)
    const p = b?.paths.get(id), end = b?.ends.get(id)
    if (!p || !end) return null
    return Math.abs(end[0] - e.from.x) < 0.5 && Math.abs(end[1] - e.from.y) < 0.5 && Math.abs(end[2] - e.to.x) < 0.5 && Math.abs(end[3] - e.to.y) < 0.5 ? p : null
  }
  // Bundling runs in a Web Worker (a 1,500-edge network takes about a second); one request at a time.
  const workerRef = useRef<Worker | null>(null)
  const inFlight = useRef(false)
  const seqRef = useRef(0)
  const computeBundles = (net: Network) => {
    bundleTimer.current = null
    if (!isBundled()) { bundleRef.current = null; return }
    const es = visEdges(net)
    const input = es.map((e) => ({ id: String(e.id), x1: e.from.x, y1: e.from.y, x2: e.to.x, y2: e.to.y }))
    const ends = new Map(es.map((e) => [String(e.id), [e.from.x, e.from.y, e.to.x, e.to.y] as [number, number, number, number]]))
    const done = (paths: Map<string, BundlePath> | null) => {
      inFlight.current = false
      if (netRef.current !== net) return
      bundleRef.current = paths ? { paths, ends } : null
      if (paths) net.redraw()
    }
    const inPage = () => done(bundleEdges(input) as Map<string, BundlePath> | null)
    if (typeof Worker === 'undefined') { inPage(); return }
    try {
      workerRef.current ??= new Worker(new URL('../lib/edgeBundling.worker.ts', import.meta.url), { type: 'module' })
    } catch { inPage(); return }
    const seq = ++seqRef.current
    inFlight.current = true
    workerRef.current.onmessage = (ev: MessageEvent<{ seq: number; paths: [string, BundlePath][] | null }>) => {
      if (ev.data.seq === seqRef.current) done(ev.data.paths ? new Map(ev.data.paths) : null)
    }
    workerRef.current.onerror = () => { workerRef.current?.terminate(); workerRef.current = null; inPage() }
    workerRef.current.postMessage({ seq, edges: input })
  }
  /** Draw the bundled edges under the nodes; an edge whose nodes moved is drawn straight until the bundles are recomputed. */
  const drawBundles = (net: Network, ctx: CanvasRenderingContext2D) => {
    if (!isBundled()) return
    const st = styleRef.current
    let stale = false
    const draw = (e: VisEdge, color: string, alpha: number, extra = 0) => {
      const p = freshPath(e)
      if (!p) stale = true
      ctx.beginPath()
      if (p) tracePath(ctx, blendPath(p, st.bundling)); else { ctx.moveTo(e.from.x, e.from.y); ctx.lineTo(e.to.x, e.to.y) }
      ctx.strokeStyle = color; ctx.globalAlpha = alpha; ctx.lineWidth = (e.options.width ?? 1) + extra
      const dash = e.options.dashes
      ctx.setLineDash(dash ? (Array.isArray(dash) ? dash : [5, 5]) : [])
      ctx.stroke()
    }
    ctx.save()
    ctx.lineCap = 'round'
    const top: VisEdge[] = []
    for (const e of visEdges(net)) {
      if (e.selected || e.hover) { top.push(e); continue }
      const c = e.options.color
      draw(e, (c.inherit && !c.color ? e.from.options.color.border : c.color) ?? '#9ca3af', st.edgeOpacity)
    }
    for (const e of top) draw(e, e.selected ? '#f97316' : '#8b5cf6', 1, 1)
    ctx.restore()
    if (stale && !inFlight.current) {
      if (bundleTimer.current) clearTimeout(bundleTimer.current)
      bundleTimer.current = setTimeout(() => { if (netRef.current === net) computeBundles(net) }, 300)
    }
  }
  /** SVG paths of bundled edges (straight while a bundle is out of date), drawn at the style's opacity. */
  const svgBundle = () => {
    if (!isBundled()) return undefined
    const st = styleRef.current
    return (e: VisEdge) => {
      if (e.from === e.to) return null
      const p = freshPath(e)
      return { d: p ? pathData(blendPath(p, st.bundling)) : `M${e.from.x},${e.from.y} L${e.to.x},${e.to.y}`, opacity: st.edgeOpacity }
    }
  }
  // Export source: the canvas redrawn at the chosen resolution, or the network rebuilt as SVG.
  const sourceRef = useRef((name?: string): ImageSource | null => {
    if (!netRef.current || !ref.current) return null
    // Look the network up when saving: it is rebuilt whenever its data changes.
    const current = () => {
      const net = netRef.current, el = ref.current
      if (!net || !el) throw new Error('The network is no longer shown.')
      return { net, el }
    }
    const withExportState = <T,>(o: RenderOptions, fn: (net: Network, el: HTMLDivElement) => T): T => {
      const { net, el } = current()
      const sel = { nodes: net.getSelectedNodes(), edges: net.getSelectedEdges() }
      if (o.plain) net.unselectAll()
      const { fg, bg } = themeColors()
      if (o.light) net.setOptions({ nodes: { font: { color: LIGHT.heading, strokeColor: '#ffffff' } } })
      try { return fn(net, el) } finally {
        if (o.light) net.setOptions({ nodes: { font: visOptions(styleRef.current, fg, bg).nodes?.font as never } })
        if (o.plain) { try { net.setSelection(sel, { unselectAll: true, highlightEdges: false }) } catch { /* ids gone */ } }
        net.redraw()
      }
    }
    return {
      name: name ?? nameRef.current,
      size: () => networkExportSize(ref.current, titleRef.current, legendRef.current),
      features: { area: true, selection: !!selectRef.current },
      svg: (o) => withExportState(o, (net, el) => networkSvg(net, el, o, el.clientWidth, el.clientHeight, titleRef.current, svgBundle(), legendRef.current, styleRef.current.labelBold)),
      raster: (o) => withExportState(o, (net, el) => {
        const W = el.clientWidth, H = el.clientHeight, k = o.scale
        const view = { position: net.getViewPosition(), scale: net.getScale() }
        const prev = { w: el.style.width, h: el.style.height }
        el.style.width = `${W * k}px`; el.style.height = `${H * k}px`
        net.setSize(`${W * k}px`, `${H * k}px`)
        if (o.area === 'all') net.fit({ animation: false })
        else net.moveTo({ position: view.position, scale: view.scale * k, animation: false })
        net.redraw()
        const out = document.createElement('canvas')
        const tH = headerBand(W, titleRef.current, legendRef.current) * k
        out.width = W * k; out.height = H * k + tH
        const ctx = out.getContext('2d')!
        if (o.background) { ctx.fillStyle = o.background; ctx.fillRect(0, 0, out.width, out.height) }
        const c = el.querySelector('canvas')
        if (c) ctx.drawImage(c, 0, tH, W * k, H * k)
        if (titleRef.current) {
          ctx.fillStyle = o.light ? LIGHT.heading : themeColors().fg
          ctx.font = `700 ${16 * k}px Inter, system-ui, sans-serif`
          ctx.textBaseline = 'alphabetic'
          ctx.fillText(titleRef.current, 12 * k, 26 * k)
        }
        const lg = legendRef.current
        if (lg?.length) {
          const l = legendSlots(lg, W), ts = getChartText()
          ctx.font = `${ts.legend.bold ? '700 ' : ''}${legendFont() * k}px ${ts.family || 'Inter, system-ui, sans-serif'}`
          ctx.textBaseline = 'middle'
          l.slots.forEach((slot, i) => {
            const it = lg[i], x = slot.x * k, cy = ((titleRef.current ? TITLE_BAND : 0) + (slot.row + 0.5) * l.row) * k
            ctx.globalAlpha = 1
            if (it.kind === 'node') { ctx.beginPath(); ctx.arc(x + 7 * k, cy, 7 * k, 0, 2 * Math.PI); ctx.fillStyle = it.color; ctx.fill() }
            else { ctx.beginPath(); ctx.moveTo(x, cy); ctx.lineTo(x + 14 * k, cy); ctx.strokeStyle = it.color; ctx.lineWidth = 3 * k; ctx.stroke() }
            ctx.fillStyle = o.light ? LIGHT.heading : themeColors().fg
            ctx.fillText(it.label, x + 22 * k, cy)
          })
        }
        el.style.width = prev.w; el.style.height = prev.h
        net.setSize(prev.w || '100%', prev.h || `${H}px`)
        net.moveTo({ position: view.position, scale: view.scale, animation: false })
        return out
      }),
    }
  })
  /** "Keep names apart": move nodes just enough that no node or name covers another. */
  const spreadNames = (net: Network) => {
    const st = styleRef.current
    if (!st.spread || !st.labels || st.engine === 'hierarchical') return
    setTimeout(() => {   // after vis-network has drawn (and so measured) every name
      if (netRef.current !== net) return
      const at = net.getPositions(), ids = Object.keys(at)
      if (ids.length > 400) return
      const boxes = ids.map((id) => { const b = net.getBoundingBox(id), body = (net as unknown as { body: { nodes: Record<string, VisNode> } }).body.nodes[id], ls = body?.labelModule?.size
        const x0 = Math.min(b.left, ls?.width ? ls.left : b.left), x1 = Math.max(b.right, ls?.width ? ls.left + ls.width : b.right)
        const y1 = Math.max(b.bottom, ls?.height ? ls.top + ls.height : b.bottom)
        return { x: (x0 + x1) / 2, y: (b.top + y1) / 2, w: x1 - x0 + st.labelSize, h: y1 - b.top + 6 } })
      separateBoxes(boxes).forEach(([dx, dy], i) => { if (dx || dy) net.moveNode(ids[i], at[ids[i]].x + dx, at[ids[i]].y + dy) })
      net.fit()
    }, 60)
  }
  const [brushMode, setBrushMode] = useState<BrushMode>('click')
  const brush = useBrush(brushMode, (x, y) => {
    const r = ref.current!.getBoundingClientRect()
    return [x - r.left, y - r.top]
  }, (poly, additive) => {
    const net = netRef.current
    if (!net) return
    const pos = net.getPositions()
    const ids = Object.keys(pos).filter((id) => !net.isCluster(id) && pointInPolygon((({ x, y }) => [x, y] as [number, number])(net.canvasToDOM(pos[id])), poly))
    try { net.selectNodes(ids, false) } catch { /* ignore */ }
    selectRef.current?.(ids, additive)
  })

  useEffect(() => {
    if (!ref.current) return
    const st = styleRef.current
    const { fg, bg } = themeColors()
    const bundled = bundlingOn(st, edges.length, MAX_BUNDLE_EDGES)
    const net = new Network(ref.current, graphData(nodes, edges, st, null, bundled), visOptions(st, fg, bg, bundled))
    appliedRef.current = st
    netRef.current = net
    engineRef.current = st.engine
    bundleRef.current = null
    inFlight.current = false
    net.on('beforeDrawing', (ctx: CanvasRenderingContext2D) => drawBundles(net, ctx))
    net.on('click', (p: { nodes: string[]; event?: { srcEvent?: MouseEvent } }) => {
      const src = p.event?.srcEvent
      selectRef.current?.(p.nodes.map(String).filter((id) => !net.isCluster(id)), !!(src && (src.shiftKey || src.metaKey || src.ctrlKey)))
    })
    net.on('doubleClick', (p: { nodes: string[] }) => {
      const id = p.nodes[0]
      if (id !== undefined && net.isCluster(id)) net.openCluster(id)
    })
    net.on('stabilizationIterationsDone', () => {
      if (styleRef.current.freeze || styleRef.current.spread) net.setOptions({ physics: { enabled: false } })
      spreadNames(net)
    })
    net.once('afterDrawing', () => { if (st.engine === 'precomputed') spreadNames(net); net.fit() })
    if (handleRef) {
      let clusterSeq = 0
      const clusterNode = (label: string) => ({ shape: 'database', color: '#8b5cf6', font: { color: themeColors().fg }, label, borderWidth: 2 })
      handleRef.current = {
        fit: () => net.fit({ animation: { duration: 400, easingFunction: 'easeInOutQuad' } }),
        toPng: (filename) => {
          const canvas = ref.current?.querySelector('canvas')
          if (!canvas) return
          canvas.toBlob((blob) => {
            if (!blob) return
            const a = document.createElement('a')
            a.href = URL.createObjectURL(blob)
            a.download = filename.endsWith('.png') ? filename : `${filename}.png`
            a.click()
            setTimeout(() => URL.revokeObjectURL(a.href), 1000)
          })
        },
        clusterHubs: () => {
          const before = Object.keys(net.getPositions()).length
          net.clusterByHubsize(undefined, {
            processProperties: (cluster: Record<string, unknown>, nodesIn: unknown[]) => ({ ...cluster, ...clusterNode(`${nodesIn.length} nodes`), id: `cluster:hub:${++clusterSeq}` }),
          } as never)
          return before - Object.keys(net.getPositions()).length
        },
        clusterOutliers: () => {
          const before = Object.keys(net.getPositions()).length
          net.clusterOutliers({
            processProperties: (cluster: Record<string, unknown>, nodesIn: unknown[]) => ({ ...cluster, ...clusterNode(`+${nodesIn.length - 1}`), id: `cluster:leaf:${++clusterSeq}` }),
          } as never)
          return before - Object.keys(net.getPositions()).length
        },
        openClusters: () => {
          for (let i = 0; i < 20; i++) {
            const ids = Object.keys(net.getPositions()).filter((id) => net.isCluster(id))
            if (!ids.length) break
            ids.forEach((id) => net.openCluster(id))
          }
        },
        exportImage: (name) => { const s = sourceRef.current(name); if (s) openImageExport(s) },
        setPhysicsRunning: (on) => {
          if (styleRef.current.engine === 'precomputed' || styleRef.current.engine === 'hierarchical') return
          net.setOptions({ physics: { enabled: on } })
          if (on) net.startSimulation(); else net.stopSimulation()
        },
      }
    }
    return () => {
      if (bundleTimer.current) { clearTimeout(bundleTimer.current); bundleTimer.current = null }
      net.destroy()
      netRef.current = null
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [nodes, edges, handleRef])

  useEffect(() => () => { workerRef.current?.terminate(); workerRef.current = null }, [])

  // Apply style changes without rebuilding the network.
  const appliedRef = useRef(style)
  useEffect(() => {
    styleRef.current = style
    const net = netRef.current
    if (!net) return
    // Moving the bundling slider (bundled before and after) only redraws: the nodes stay where they are.
    const prev = appliedRef.current
    appliedRef.current = style
    const onlyBundling = (Object.keys(style) as (keyof NetworkStyle)[]).every((k) => k === 'bundling' || style[k] === prev[k])
    if (onlyBundling && bundlingOn(style, edges.length, MAX_BUNDLE_EDGES) === bundlingOn(prev, edges.length, MAX_BUNDLE_EDGES)) { net.redraw(); return }
    const sameEngine = engineRef.current === style.engine
    const positions = sameEngine ? net.getPositions() : null
    const { fg, bg } = themeColors()
    const bundled = bundlingOn(style, edges.length, MAX_BUNDLE_EDGES)
    net.setOptions(visOptions(style, fg, bg, bundled))
    net.setData(graphData(nodes, edges, style, positions, bundled))
    engineRef.current = style.engine
    if (!sameEngine) net.once('afterDrawing', () => net.fit())
    if (style.spread && (!prev.spread || prev.labelSize !== style.labelSize || prev.labelBold !== style.labelBold)) net.once('afterDrawing', () => spreadNames(net))
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [style])

  useEffect(() => {
    const net = netRef.current
    if (!net) return
    try {
      net.selectNodes(selected ?? [], false)
    } catch {
      /* ids not in this graph */
    }
  }, [selected, nodes, style])

  return (
    <>
      {title && <div className="figure-title">{title}</div>}
      <div className="plot-tools">
        {onSelect && <BrushModes mode={brushMode} onChange={setBrushMode} />}
        <ExportImageButton source={() => sourceRef.current()} />
      </div>
      {!!legend?.length && (
        <div className="network-legend small" aria-label="Legend">
          {legend.map((it) => (
            <span key={`${it.kind}:${it.label}`} className="network-legend-item">
              <i className={it.kind === 'node' ? 'network-legend-dot' : 'network-legend-line'} style={{ background: it.color }} />{it.label}
            </span>
          ))}
        </div>
      )}
      {style.bundling > 0 && edges.length > MAX_BUNDLE_EDGES && (
        <p className="muted small">Edge bundling is used for networks of up to {MAX_BUNDLE_EDGES.toLocaleString('en-US')} edges; this one has {edges.length.toLocaleString('en-US')}, so its edges are drawn unbundled.</p>
      )}
      <div className="network-wrap" style={{ height }}>
        <div ref={ref} className="network" style={{ height }} />
        {brushMode !== 'click' && (
          <svg className="brush-overlay" {...brush.handlers}>
            {brush.path && <path d={brush.path} />}
          </svg>
        )}
      </div>
    </>
  )
}
