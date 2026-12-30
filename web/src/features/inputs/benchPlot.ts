// Bench data figures: bar, scatter-dot, box, violin or stacked bar charts of the
// values per group and target, with points (shape, size, jitter), error bars (SD / SEM / 95% CI),
// p-value brackets, axis titles and ranges, log scale, an optional axis break and the figure size.
import { autoBreak, nice } from '../../lib/axisBreak'
import type { ChartText } from '../../lib/chartText'

export type PlotKind = 'bar' | 'dots' | 'box' | 'violin' | 'stacked'
export type Shape = 'circle' | 'triangle-up' | 'square' | 'diamond' | 'cross' | 'x' | 'triangle-down' | 'star'
export interface PlotOpts {
  kind: PlotKind
  errBar: 'sd' | 'sem' | 'ci'
  /** Error-bar cap width (px). */
  cap: number
  /** Bar / box / violin width as a share of the space for one group (0.2–1). */
  width: number
  points: boolean
  shape: Shape
  /** A different shape for each group (in the order above). */
  shapePerGroup: boolean
  hollow: boolean
  pointSize: number
  /** Horizontal spread of the points (0 = in a line, 1 = across the bar). */
  jitter: number
  pvals: 'off' | 'stars' | 'exact'
  hideNs: boolean
  /** Comparisons the user switched off, as "A vs B" (the p-value of a pair is not drawn). */
  hiddenPairs: string[]
  style: 'color' | 'bw'
  yTitle: string
  xTitle: string
  yMin: string
  yMax: string
  logY: boolean
  font: number
  brk: 'off' | 'auto' | 'custom'
  brkFrom: string
  brkTo: string
  /** Figure size on screen and in the exported image (px); width 0 = the width of the window. */
  figW: number
  /** Title above the figure, written by the user ('' = none). */
  title: string
  /** Write the test on the figure (top right). */
  testNote: boolean
  figH: number
  /** Font of all the text ('' = the app's font; Arial in black & white). */
  family: string
  /** Text style of the plot title and the axis titles: size (0 = automatic), bold, italic. */
  titleSize: number; titleBold: boolean; titleItalic: boolean
  yTitleSize: number; yTitleBold: boolean; yTitleItalic: boolean
  xTitleSize: number; xTitleBold: boolean; xTitleItalic: boolean
  /** Where the legend goes (groups; targets in stacked bars), and its text. */
  legendPos: LegendPos; legendSize: number; legendBold: boolean; legendItalic: boolean
  /** The numbers and names along the axes: size (0 = automatic), bold, italic, and the angle of the x labels. */
  tickSize: number; tickBold: boolean; tickItalic: boolean; tickAngle: number
  /** The y tick labels (the tick* fields above are the x tick labels). */
  yTickSize: number; yTickBold: boolean; yTickItalic: boolean
}
export type LegendPos = 'bottom' | 'top' | 'right' | 'inside-tr' | 'inside-tl' | 'off'
export const LEGEND_POS: [LegendPos, string][] = [['bottom', 'Below'], ['top', 'Above'], ['right', 'Right'],
  ['inside-tr', 'Inside, top right'], ['inside-tl', 'Inside, top left'], ['off', 'Hidden']]
export type TextStyleKey = 'title' | 'yTitle' | 'xTitle' | 'legend' | 'tick' | 'yTick'
/** Whether a comparison's p-value is drawn: not 'ns' when those are hidden, and not a pair switched off. */
export const pairShown = (o: Pick<PlotOpts, 'hideNs' | 'hiddenPairs'>, c: { a: string; b: string; stars: string }) =>
  (!o.hideNs || c.stars !== 'ns') && !(o.hiddenPairs ?? []).includes(`${c.a} vs ${c.b}`)
export const DEFAULT_PLOT: PlotOpts = {
  kind: 'bar', errBar: 'sd', cap: 6, width: 0.8, points: true, shape: 'circle', shapePerGroup: false, hollow: false, pointSize: 8, jitter: 0.5,
  pvals: 'stars', hideNs: false, hiddenPairs: [], style: 'color', yTitle: '', xTitle: '', yMin: '', yMax: '', logY: false, font: 13,
  brk: 'off', brkFrom: '', brkTo: '', figW: 0, figH: 420, title: '', testNote: false,
  family: '', titleSize: 0, titleBold: true, titleItalic: false, yTitleSize: 0, yTitleBold: false, yTitleItalic: false, xTitleSize: 0, xTitleBold: false, xTitleItalic: false,
  legendPos: 'bottom', legendSize: 0, legendBold: false, legendItalic: false,
  tickSize: 0, tickBold: false, tickItalic: false, tickAngle: 0, yTickSize: 0, yTickBold: false, yTickItalic: false,
}
export const SHAPES: { value: Shape; label: string }[] = [
  { value: 'circle', label: '● Circle' }, { value: 'triangle-up', label: '▲ Triangle' }, { value: 'square', label: '■ Square' },
  { value: 'diamond', label: '◆ Diamond' }, { value: 'triangle-down', label: '▼ Triangle down' }, { value: 'cross', label: '✚ Cross' },
  { value: 'x', label: '✖ X' }, { value: 'star', label: '★ Star' },
]

/** A sentence on lines of at most `n` characters, for a note on the figure. */
export function wrapNote(s: string, n = 44): string {
  const out: string[] = ['']
  for (const w of s.split(/\s+/)) { const l = out[out.length - 1]; if (l && l.length + w.length + 1 > n) out.push(w); else out[out.length - 1] = l ? `${l} ${w}` : w }
  return out.map((l) => l.replace(/&/g, '&amp;').replace(/</g, '&lt;')).join('<br>')
}

/** The figure options with the text style shared by all charts (font; title, axis, tick and legend text). */
export function withChartText(o: PlotOpts, t: ChartText): PlotOpts {
  return { ...o, family: t.family, tickAngle: t.tickAngle,
    titleSize: t.title.size, titleBold: t.title.bold, titleItalic: t.title.italic,
    yTitleSize: t.yTitle.size, yTitleBold: t.yTitle.bold, yTitleItalic: t.yTitle.italic,
    xTitleSize: t.xTitle.size, xTitleBold: t.xTitle.bold, xTitleItalic: t.xTitle.italic,
    tickSize: t.xTick.size, tickBold: t.xTick.bold, tickItalic: t.xTick.italic,
    yTickSize: t.yTick.size, yTickBold: t.yTick.bold, yTickItalic: t.yTick.italic,
    legendSize: t.legend.size, legendBold: t.legend.bold, legendItalic: t.legend.italic }
}

/**
 * Width of the figure when the user has not set one: one gene / readout gets a figure sized to its groups
 * (wide enough for the title) instead of the whole window; several keep the window's width (null).
 */
export function autoFigWidth(nTargets: number, nGroups: number, o: PlotOpts): number | null {
  if (o.figW || nTargets !== 1 || o.kind === 'stacked') return null
  const titleW = o.title.trim().length * (o.titleSize || o.font + 5) * 0.6 + 60
  // 95 px per group at the default bar width (80%), less for narrower bars: the plot shrinks with them.
  const perGroup = 95 * (o.width + 0.2)
  return Math.round(Math.max(220, (nGroups - 1 + 1.6) * perGroup + 100 + o.font * 2, titleW))
}

/** Where the groups of a target sit: the slot of one group (`step`, in x-axis units) and its bar / box / violin width.
 *  The gap between neighbouring groups stays 20% of a unit whatever the width, so narrower bars sit closer together. */
export function groupStep(k: number, width: number) {
  const unit = Math.min(0.85 / k, 0.3, 0.95 / (k * (width + 0.2)))
  const barW = unit * width, gap = unit * 0.2
  return { barW, gap, step: barW + gap }
}

/** The narrowest the figure may get (px) so neighbouring groups stay at least a fixed distance apart on screen
 *  (wide enough for their points), instead of overlapping in a small window. 0 = no limit (stacked bars). */
export function minFigWidth(nTargets: number, nGroups: number, o: PlotOpts): number {
  if (o.kind === 'stacked' || nTargets < 1 || nGroups < 1) return 0
  const { step } = groupStep(nGroups, o.width)
  const minStepPx = Math.max(34, o.pointSize * 2.6)
  // The x axis spans the groups with 0.8 of a step either side (one target), or one unit per target plus 0.2.
  const span = nTargets === 1 ? ((nGroups - 1) + 1.6) * step : nTargets + 0.2
  return Math.round(minStepPx * span / step + 100 + o.font * 2)
}

/** The figure's width (px, null = the window's), the min-width to apply and the width below which groups may overlap.
 *  The minimum holds only for an automatic width: a width the user typed is kept, and `narrow` says it is below the minimum. */
export function figWidths(nTargets: number, nGroups: number, o: PlotOpts): { width: number | null; minWidth: number | undefined; needed: number; narrow: boolean } {
  const needed = minFigWidth(nTargets, nGroups, o)
  if (o.figW) return { width: o.figW, minWidth: undefined, needed, narrow: needed > 0 && o.figW < needed }
  return { width: autoFigWidth(nTargets, nGroups, o), minWidth: needed || undefined, needed, narrow: false }
}

/** What the figure needs from a bench result. */
export interface FigTarget {
  target: string; error?: string
  values: { group: string; sample: string; value: number }[]
  /** On a log scale: mean = geometric mean fold change; log2Mean / log2Sd / log2Sem give multiplicative error bars. */
  summary: { group: string; n: number; mean: number; sd: number | null; sem: number | null; log2Mean?: number | null; log2Sd?: number | null; log2Sem?: number | null }[]
  comparisons?: { a: string; b: string; p: number; stars: string }[]
}
export interface FigInput { targets: FigTarget[]; groups: string[]; control: string; logScale: boolean }

const BW_FILLS = ['#ffffff', '#bdbdbd', '#636363', '#000000', '#e6e6e6', '#8c8c8c', '#404040', '#d0d0d0']
const DARK = new Set(['#636363', '#000000', '#404040', '#8c8c8c'])
const T975 = [12.706, 4.303, 3.182, 2.776, 2.571, 2.447, 2.365, 2.306, 2.262, 2.228, 2.201, 2.179, 2.160, 2.145, 2.131, 2.120, 2.110, 2.101, 2.093, 2.086,
  2.080, 2.074, 2.069, 2.064, 2.060, 2.056, 2.052, 2.048, 2.045, 2.042]
const t975 = (df: number) => (df < 1 ? NaN : df <= 30 ? T975[df - 1] : 1.96 + 2.4 / df)
const fmtP = (p: number) => (p < 0.0001 ? 'p < 0.0001' : `p = ${p < 0.01 ? p.toPrecision(2) : p.toFixed(3)}`)
const num = (s: string) => (s.trim() === '' ? null : Number.isFinite(Number(s)) ? Number(s) : null)
const hash = (s: string) => { let h = 0; for (const ch of s) h = (h * 31 + ch.charCodeAt(0)) >>> 0; return (h % 1000) / 1000 - 0.5 }

/** The Plotly figure for the chosen chart type and style; `colorOf` gives each group's colour. */
export function benchFigure(res: FigInput, o: PlotOpts, colorOf: (group: string, i: number) => string, defaultYTitle: string) {
  // Values are drawn even when the test could not be run (e.g. a group with no variation).
  const ts = res.targets.filter((t) => t.values.length)
  const groups = res.groups
  const bw = o.style === 'bw'
  const ink = '#000000'
  const fill = (gi: number) => (bw ? BW_FILLS[gi % BW_FILLS.length] : colorOf(groups[gi], gi))
  const family = o.family || (bw ? 'Arial, Helvetica, sans-serif' : '')
  const font = { size: o.font, ...(family ? { family } : {}), ...(bw ? { color: ink } : {}) }
  // The font of the plot title or an axis title: size (0 = automatic), bold, italic.
  const tfont = (k: TextStyleKey, auto: number) => ({ size: o[`${k}Size`] || auto, weight: o[`${k}Bold`] ? 'bold' : 'normal', style: o[`${k}Italic`] ? 'italic' : 'normal',
    ...(family ? { family } : {}), ...(bw ? { color: ink } : {}) })
  const axisStyle = { showline: true, linecolor: bw ? ink : '#6b7280', linewidth: 1.2, ticks: 'outside', tickcolor: bw ? ink : '#6b7280', showgrid: false, zeroline: false,
    tickfont: tfont('tick', o.font), automargin: true }
  // Slanted or vertical names under the x axis (long gene or group names).
  const xTicks = { tickangle: -o.tickAngle }
  const yTicks = { tickfont: tfont('yTick', o.font) }
  const title = o.title.trim()
  const page = { font, ...(bw ? { paper_bgcolor: '#ffffff', plot_bgcolor: '#ffffff' } : {}),
    ...(title ? { title: { text: title, x: 0.5, xanchor: 'center', y: 0.98, yanchor: 'top', font: tfont('title', o.font + 5) } } : {}) }
  const topM = title ? 20 + (o.titleSize || o.font + 5) * 2 : 10
  const yTitle = o.yTitle.trim() || defaultYTitle
  const inside = { bgcolor: bw ? 'rgba(255,255,255,0.85)' : 'rgba(255,255,255,0.75)', bordercolor: bw ? ink : '#d1d5db', borderwidth: 1 }
  const legend = { font: tfont('legend', o.font), ...({
    bottom: { orientation: 'h', x: 0.5, xanchor: 'center', y: o.tickAngle ? -0.3 : -0.18, yanchor: 'top' },
    top: { orientation: 'h', x: 0.5, xanchor: 'center', y: 1.02, yanchor: 'bottom' },
    right: { orientation: 'v', x: 1.02, xanchor: 'left', y: 1, yanchor: 'top' },
    'inside-tr': { orientation: 'v', x: 0.99, xanchor: 'right', y: 0.99, yanchor: 'top', ...inside },
    'inside-tl': { orientation: 'v', x: 0.01, xanchor: 'left', y: 0.99, yanchor: 'top', ...inside },
    off: {},
  } as Record<LegendPos, object>)[o.legendPos] }
  const showlegend = o.legendPos !== 'off'

  // ---- stacked bars: one bar per group, one segment per target (e.g. cell-cycle phases) ----
  if (o.kind === 'stacked') {
    const data = ts.map((t, i) => ({
      type: 'bar', name: t.target, x: groups, y: groups.map((g) => t.summary.find((s) => s.group === g)?.mean ?? null), width: o.width * 0.8,
      marker: { color: bw ? BW_FILLS[i % BW_FILLS.length] : colorOf(t.target, i), line: { color: bw ? ink : '#ffffff', width: 1 } },
      hovertemplate: `${t.target}: %{y:.3g}<extra>%{x}</extra>`,
      text: o.pvals === 'off' ? undefined : groups.map((g) => { const c = t.comparisons?.find((x) => x.a === g && x.b === res.control); return c && pairShown(o, c) ? (o.pvals === 'exact' ? fmtP(c.p) : c.stars) : '' }),
      textposition: 'inside', insidetextanchor: 'middle',
      textfont: { color: bw ? (DARK.has(BW_FILLS[i % BW_FILLS.length]) ? '#ffffff' : ink) : '#ffffff', size: o.font - 1 },
    }))
    // One bound set: the other stays automatic. Log axis: Plotly takes the range in log10 units.
    const yr = [num(o.yMin), num(o.yMax)].map((v) => (v == null ? null : o.logY ? Math.log10(Math.max(v, 1e-12)) : v))
    const yRange = yr[0] != null && yr[1] != null ? { range: yr }
      : yr[0] != null ? { range: yr, autorange: 'max', rangemode: 'tozero' } : yr[1] != null ? { range: yr, autorange: 'min', rangemode: 'tozero' } : { rangemode: 'tozero' }
    // A category axis: group names such as 0, 24, 48 (hours) are names, not positions on a number line.
    return { data, layout: { ...page, barmode: 'stack', xaxis: { ...axisStyle, ...xTicks, type: 'category', categoryorder: 'array', categoryarray: groups, title: { text: o.xTitle, font: tfont('xTitle', o.font) } },
      yaxis: { ...axisStyle, ...yTicks, title: { text: yTitle, font: tfont('yTitle', o.font) }, type: o.logY ? 'log' : 'linear', ...yRange },
      legend, showlegend, margin: { l: 70, r: 10, t: topM, b: 80 } }, broken: null as [number, number] | null }
  }

  // ---- one slot per target, the groups side by side within it ----
  const k = groups.length
  // The gap between neighbouring bars stays the same whatever their width (20% of a unit, as at the default
  // width of 80%): narrower bars sit closer together instead of drifting apart.
  const { barW, step } = groupStep(k, o.width)
  const one = ts.length === 1
  const pos = (ti: number, gi: number) => ti + (gi - (k - 1) / 2) * step
  const stat = (t: FigTarget, g: string) => t.summary.find((x) => x.group === g)
  const mean = (t: FigTarget, g: string) => stat(t, g)?.mean ?? NaN
  // Error bar above and below the mean. Fold changes (log scale): SD / SEM / CI of log2 values, as multiples of the
  // geometric mean, so the bar is uneven; otherwise the same both ways.
  const errs = (t: FigTarget, g: string): [number, number] => {
    const s = stat(t, g)
    if (!s) return [0, 0]
    const pick = (sd: number | null | undefined, sem: number | null | undefined) => (o.errBar === 'sd' ? sd : o.errBar === 'sem' ? sem : sem != null ? sem * t975(s.n - 1) : null) ?? 0
    if (res.logScale && s.log2Mean != null && Number.isFinite(s.log2Mean)) {
      const e = pick(s.log2Sd, s.log2Sem)
      return [Math.max(0, 2 ** (s.log2Mean + e) - s.mean), Math.max(0, s.mean - 2 ** (s.log2Mean - e))]
    }
    const e = pick(s.sd, s.sem)
    return [e, e]
  }
  const vals = (t: FigTarget, g: string) => t.values.filter((v) => v.group === g).map((v) => v.value)
  const showsBars = o.kind === 'bar' || o.kind === 'dots'
  // Violin bandwidth: Silverman's rule, but at least 4% of the data's span, so small groups (n = 3) or identical
  // values still give a rounded shape instead of a flat line.
  const dataSpan0 = (() => {
    const all = ts.flatMap((t) => t.values.map((v) => v.value)).filter(Number.isFinite)
    return (Math.max(...all, 0) - Math.min(0, ...all)) || 1
  })()
  const violinBw = (v: number[]) => {
    const n = v.length, m = v.reduce((a, b) => a + b, 0) / n
    const sd = n > 1 ? Math.sqrt(v.reduce((a, b) => a + (b - m) ** 2, 0) / (n - 1)) : 0
    return Math.max(1.06 * sd * n ** -0.2, dataSpan0 * 0.04)
  }
  // A violin ('soft' span) reaches two bandwidths past its highest value: brackets go above that (the axis bottom stays as it was).
  const reach = (t: FigTarget, g: string) => { const v = vals(t, g); return o.kind === 'violin' && v.length ? 2 * violinBw(v) : 0 }
  const top = (t: FigTarget, g: string) => Math.max(showsBars ? mean(t, g) + errs(t, g)[0] : -Infinity, ...(o.points || !showsBars ? vals(t, g) : [-Infinity])) + reach(t, g)
  const bottom = (t: FigTarget, g: string) => Math.min(showsBars ? mean(t, g) - errs(t, g)[1] : Infinity, ...(o.points || !showsBars ? vals(t, g) : [Infinity]))
  // Brackets, labels and the range are placed in axis units: log10 of the value on a log axis (as Plotly wants).
  const T = (y: number) => (o.logY ? Math.log10(Math.max(y, 1e-12)) : y)
  const rawTops = ts.flatMap((t) => groups.map((g) => top(t, g))).filter(Number.isFinite)
  const rawBottoms = ts.flatMap((t) => groups.map((g) => bottom(t, g))).filter(Number.isFinite)
  let ymax = Math.max(...rawTops.map(T), res.logScale ? T(1) : o.logY ? -Infinity : 0)
  // Log axis: a bottom at or below 0 (mean − SD, or a zero value) cannot be shown; the group's lowest positive point
  // or mean is used instead, and Plotly clips the error bar at the axis.
  const posBottom = (t: FigTarget, g: string) => {
    const b = bottom(t, g)
    if (b > 0) return b
    const p = [...(o.points || !showsBars ? vals(t, g) : []), showsBars ? mean(t, g) : NaN].filter((v) => v > 0)
    return p.length ? Math.min(...p) : NaN
  }
  const logBottoms = o.logY ? ts.flatMap((t) => groups.map((g) => posBottom(t, g))).filter(Number.isFinite) : []
  const ymin = o.logY ? T(logBottoms.length ? Math.min(...logBottoms) : 1) : Math.min(0, ...rawBottoms)
  // One readout (e.g. viability): its name is the y-axis title; with several, the default title.
  const yTitleXY = o.yTitle.trim() || (one && !res.logScale && ts[0].target !== 'value' ? ts[0].target : defaultYTitle)

  // p-value brackets: each comparison of a target as a bracket over its two groups, shortest lowest.
  type Bracket = { ti: number; x0: number; x1: number; y: number; label: string; single?: boolean }
  const brackets: Bracket[] = []
  if (o.pvals !== 'off') {
    const step = (ymax - ymin || 1) * 0.075
    ts.forEach((t, ti) => {
      // One-sample tests (each group vs a value): the label alone, above the group.
      for (const c of (t.comparisons ?? []).filter((c) => c.b === 'value' && groups.includes(c.a) && pairShown(o, c))) {
        const gi = groups.indexOf(c.a)
        brackets.push({ ti, x0: pos(ti, gi), x1: pos(ti, gi), y: T(top(t, c.a)) + step * 0.3, label: o.pvals === 'exact' ? fmtP(c.p) : c.stars, single: true })
      }
      const cs = (t.comparisons ?? []).filter((c) => groups.includes(c.a) && groups.includes(c.b) && pairShown(o, c))
        .map((c) => ({ c, gi: [groups.indexOf(c.a), groups.indexOf(c.b)].sort((a, b) => a - b) }))
        .sort((a, b) => (a.gi[1] - a.gi[0]) - (b.gi[1] - b.gi[0]) || a.gi[0] - b.gi[0])
      const levels: number[] = []                                      // highest bracket so far over each group
      for (const { c, gi } of cs) {
        let base = -Infinity
        for (let g = gi[0]; g <= gi[1]; g++) base = Math.max(base, levels[g] ?? T(top(t, groups[g])))
        const y = base + step
        for (let g = gi[0]; g <= gi[1]; g++) levels[g] = y + step * 0.35
        brackets.push({ ti, x0: pos(ti, gi[0]), x1: pos(ti, gi[1]), y, label: o.pvals === 'exact' ? fmtP(c.p) : c.stars })
      }
    })
    if (brackets.length) ymax = Math.max(ymax, ...brackets.map((b) => b.y + step * 0.9))
  }

  // Axis break (linear axis only): automatic, or from ... to ... set by the user.
  let broken: [number, number] | null = null
  if (!o.logY && o.brk === 'auto') broken = autoBreak(ts.flatMap((t) => groups.map((g) => ({ top: top(t, g), bottom: bottom(t, g) }))))
  const bf = num(o.brkFrom), bt = num(o.brkTo)
  if (!o.logY && o.brk === 'custom' && bf != null && bt != null && bf > 0 && bt > bf && bt < ymax) broken = [bf, bt]
  const axes = broken ? ['y', 'y2'] : ['y']
  const ptSymbol = (gi: number) => { const s = o.shapePerGroup ? SHAPES[gi % SHAPES.length].value : o.shape; return o.hollow ? `${s}-open` : s }

  const traces = axes.flatMap((ax, ai) => groups.flatMap((g, gi) => {
    const out: Record<string, unknown>[] = []
    const xs = ts.map((_, ti) => pos(ti, gi))
    const w = barW
    const line = { color: bw ? ink : fill(gi), width: 1.5 }
    if (o.kind === 'bar') {
      out.push({ type: 'bar', name: g, showlegend: ai === 0 && !one, legendgroup: g, yaxis: ax, x: xs, y: ts.map((t) => mean(t, g)), width: w,
        error_y: { type: 'data', symmetric: false, array: ts.map((t) => errs(t, g)[0]), arrayminus: ts.map((t) => errs(t, g)[1]), visible: true, color: bw ? ink : '#374151', thickness: 1.3, width: o.cap },
        marker: bw ? { color: fill(gi), line: { color: ink, width: 1.2 } } : { color: fill(gi), opacity: o.points ? 0.35 : 0.8, line },
        hovertemplate: `${g}: %{y:.3g}<extra></extra>` })
    } else if (o.kind === 'dots') {
      // The mean as a line in x-axis units (as wide as a bar), so it narrows with the plot instead of
      // keeping a fixed pixel width and running into the next group in a small window.
      const mx = ts.flatMap((_, ti) => [xs[ti] - w / 2, xs[ti] + w / 2, null])
      const my = ts.flatMap((t) => [mean(t, g), mean(t, g), null])
      out.push({ type: 'scatter', mode: 'lines', name: g, showlegend: ai === 0 && !one, legendgroup: g, yaxis: ax, x: mx, y: my,
        line: { color: bw ? ink : fill(gi), width: 2.5 }, hoverinfo: 'skip' })
      out.push({ type: 'scatter', mode: 'markers', name: `${g} (mean)`, showlegend: false, legendgroup: g, yaxis: ax, x: xs, y: ts.map((t) => mean(t, g)),
        marker: { size: 10, opacity: 0 },
        error_y: { type: 'data', symmetric: false, array: ts.map((t) => errs(t, g)[0]), arrayminus: ts.map((t) => errs(t, g)[1]), visible: true, color: bw ? ink : fill(gi), thickness: 1.5, width: o.cap },
        hovertemplate: `${g} mean: %{y:.3g}<extra></extra>` })
    } else if (o.kind === 'box') {
      const xv = ts.flatMap((t, ti) => vals(t, g).map(() => pos(ti, gi)))
      const yv = ts.flatMap((t) => vals(t, g))
      out.push({ type: 'box', name: g, showlegend: ai === 0 && !one, legendgroup: g, yaxis: ax, x: xv, y: yv, width: w, hoverinfo: 'y', line,
        boxpoints: false, fillcolor: bw ? fill(gi) : fill(gi) + '55', boxmean: false })
    } else {
      // One violin per target, so each gets its own smoothing. Bandwidth: Silverman's rule, but at least 4% of
      // the axis, so small groups (n = 3) or identical values still give a rounded shape instead of a flat line.
      ts.forEach((t, ti) => {
        const v = vals(t, g)
        if (!v.length) return
        const bwd = violinBw(v)
        out.push({ type: 'violin', name: g, showlegend: ai === 0 && !one && ti === 0, legendgroup: g, yaxis: ax, x: v.map(() => pos(ti, gi)), y: v,
          width: w, hoverinfo: 'y', line: { color: bw ? ink : fill(gi), width: 1.3 }, fillcolor: bw ? fill(gi) : fill(gi) + '40',
          bandwidth: bwd, spanmode: 'soft', scalemode: 'width', points: false, meanline: { visible: false },
          // median and quartiles as a thin box inside
          box: { visible: true, width: 0.18, fillcolor: bw ? '#ffffff' : '#ffffff', line: { color: bw ? ink : fill(gi), width: 1.3 } } })
      })
    }
    if (o.points) {
      const pts = ts.flatMap((t, ti) => t.values.filter((v) => v.group === g).map((v) => ({ x: pos(ti, gi) + hash(v.sample + t.target) * w * o.jitter, y: v.value, s: v.sample })))
      const dark = bw && DARK.has(fill(gi))
      out.push({ type: 'scatter', mode: 'markers', name: `${g} (points)`, showlegend: false, legendgroup: g, yaxis: ax, x: pts.map((p) => p.x), y: pts.map((p) => p.y), text: pts.map((p) => p.s),
        marker: { symbol: ptSymbol(gi), size: o.pointSize,
          color: bw ? (dark ? '#ffffff' : ink) : fill(gi), line: { color: bw ? (dark ? ink : '#ffffff') : o.hollow ? fill(gi) : '#ffffff', width: o.hollow ? 1.6 : 1 } },
        hovertemplate: '%{text}: %{y:.3g}<extra></extra>' })
    }
    return out
  }))

  const upTop = nice(ymax * 1.06)
  const shapes: Record<string, unknown>[] = res.logScale && !o.logY ? [{ type: 'line', xref: 'paper', yref: 'y', x0: 0, x1: 1, y0: 1, y1: 1, line: { color: bw ? '#7a7a7a' : '#9ca3af', width: 1, dash: 'dot' } }] : []
  const annotations: Record<string, unknown>[] = []
  const yref = (y: number) => (broken && y > broken[0] ? 'y2' : 'y')
  for (const b of brackets) {
    let y = b.y
    if (broken && y > broken[0] && y < broken[1]) y = broken[1] + (upTop - broken[1]) * 0.05     // in the gap: just above it
    const r = yref(y), tick = (broken && r === 'y2' ? upTop - broken[1] : ymax - ymin) * 0.02
    const ln = { color: bw ? ink : '#374151', width: 1.2 }
    // On a log axis Plotly places annotations in log10 units but shapes in data units.
    const U = (v: number) => (o.logY ? 10 ** v : v)
    if (!b.single) shapes.push({ type: 'line', xref: 'x', yref: r, x0: b.x0, x1: b.x1, y0: U(y), y1: U(y), line: ln },
      { type: 'line', xref: 'x', yref: r, x0: b.x0, x1: b.x0, y0: U(y - tick), y1: U(y), line: ln },
      { type: 'line', xref: 'x', yref: r, x0: b.x1, x1: b.x1, y0: U(y - tick), y1: U(y), line: ln })
    annotations.push({ x: (b.x0 + b.x1) / 2, y, yref: r, text: b.label, showarrow: false, yanchor: 'bottom',
      font: { size: b.label === 'ns' || o.pvals === 'exact' ? o.font - 2 : o.font + 2, color: bw ? ink : undefined } })
  }
  const low = 0.6, high = 0.68
  if (broken) {
    for (const y of [low, high]) shapes.push({ type: 'line', xref: 'paper', yref: 'paper', x0: -0.012, x1: 0.012, y0: y - 0.014, y1: y + 0.014, line: { color: bw ? ink : '#6b7280', width: 1.5 } })
    annotations.push({ xref: 'paper', yref: 'paper', x: -0.08, y: 0.5, text: yTitleXY, textangle: -90, showarrow: false, font: tfont('yTitle', o.font + 1) })
  }
  // One target (e.g. a column table): label each group under its bar; else one label per target.
  // One target: the axis spans its groups with 0.8 of a step either side, so narrower bars give a narrower plot.
  const xEdge = (k - 1) / 2 * step + 0.8 * step
  const xaxis = { ...axisStyle, ...xTicks, anchor: 'y', range: one ? [-xEdge, xEdge] : [-0.6, ts.length - 0.4], title: { text: o.xTitle || (one && res.logScale && ts[0].target !== 'value' ? ts[0].target : ''), font: tfont('xTitle', o.font) },
    ...(one ? { tickvals: groups.map((_, gi) => pos(0, gi)), ticktext: groups } : { tickvals: ts.map((_, i) => i), ticktext: ts.map((t) => t.target) }) }
  const yr = [num(o.yMin), num(o.yMax)].map((v) => (v == null ? null : o.logY ? Math.log10(Math.max(v, 1e-12)) : v))
  const pad = (ymax - ymin) * 0.04
  const autoRange = o.logY ? [ymin - pad, ymax + pad] : [ymin < 0 ? ymin - pad : 0, ymax + pad]
  // Each bound on its own: an empty one stays automatic.
  const lo = yr[0] ?? autoRange[0], hi = yr[1] ?? autoRange[1]
  const userRange = (yr[0] != null || yr[1] != null) && hi > lo ? [lo, hi] : null
  const mode = o.kind === 'box' ? { boxmode: 'overlay' } : o.kind === 'violin' ? { violinmode: 'overlay' } : { barmode: 'overlay', bargap: 0 }
  const layout = broken
    ? { ...page, ...mode, xaxis, yaxis: { ...axisStyle, ...yTicks, domain: [0, low], range: [autoRange[0], broken[0]] },
        yaxis2: { ...axisStyle, ...yTicks, domain: [high, 1], range: [broken[1], userRange && yr[1] != null ? userRange[1] : upTop], anchor: 'x' },
        annotations, shapes, legend, showlegend, margin: { l: 75, r: 10, t: topM, b: 80 } }
    : { ...page, ...mode, xaxis, yaxis: { ...axisStyle, ...yTicks, title: { text: yTitleXY, font: tfont('yTitle', o.font) }, type: o.logY ? 'log' : 'linear', range: userRange ?? autoRange },
        annotations, shapes, legend, showlegend, margin: { l: 70, r: 10, t: topM, b: 80 } }
  return { data: traces, layout, broken }
}

