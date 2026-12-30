import { useEffect, useState, type ReactNode } from 'react'
import { Field } from '../../components/ui'
import { FontSelect, TextStyleButtons, TickAngleSelect } from '../../components/ChartTextControls'
import { DEFAULT_PLOT, LEGEND_POS, SHAPES, type PlotOpts } from './benchPlot'

/** The figure height typed in the box, kept within 200-1600 px (420 when empty). Applied when the edit is done. */
export const clampFigH = (s: string) => Math.min(1600, Math.max(200, Number(s) || 420))

/** The chart controls in three labelled groups (chart, titles, text and legend), then the "More chart options" panel.
 *  `colours` (the palette picker and its hint) is shown in the Chart group. */
export function PlotControls({ o, set, hasComparisons, canStack, colours, coloursHint }: { o: PlotOpts; set: (f: (o: PlotOpts) => PlotOpts) => void; hasComparisons: boolean; canStack: boolean; colours?: ReactNode; coloursHint?: string }) {
  const [open, setOpen] = useState(false)
  // The height box keeps what is typed and applies it on leaving the box or Enter (a clamp at each key turns 4 into 200).
  const [hDraft, setHDraft] = useState(String(o.figH))
  useEffect(() => setHDraft(String(o.figH)), [o.figH])
  const commitH = () => { const h = clampFigH(hDraft); setHDraft(String(h)); if (h !== o.figH) up('figH')(h) }
  const up = <K extends keyof PlotOpts>(k: K) => (v: PlotOpts[K]) => set((x) => ({ ...x, [k]: v }))
  const sel = <K extends keyof PlotOpts>(k: K, opts: [string, string][], label: string) => (
    <select className="input input-sm" aria-label={label} value={String(o[k])} onChange={(e) => up(k)(e.target.value as PlotOpts[K])}>
      {opts.map(([v, l]) => <option key={v} value={v}>{l}</option>)}
    </select>
  )
  const rng = (k: 'pointSize' | 'width' | 'jitter' | 'cap' | 'font', min: number, max: number, step: number, label: string, cls = '') => (
    <label className={`small row ${cls}`} style={{ gap: 6 }}>{label}
      <input type="range" min={min} max={max} step={step} value={o[k]} onChange={(e) => up(k)(Number(e.target.value))} style={{ width: 90 }} />
      <span className="muted">{k === 'width' || k === 'jitter' ? `${Math.round(o[k] * 100)}%` : o[k]}</span>
    </label>
  )
  const stacked = o.kind === 'stacked'
  // A title box, then its size, bold and italic: shared by all the charts in Flame.
  const titleBox = (k: 'title' | 'yTitle' | 'xTitle', label: string, placeholder: string) => (
    <Field label={label}>
      <span className="row bench-title-box" style={{ gap: 4 }}>
        <input className="input input-sm" value={o[k]} maxLength={140} placeholder={placeholder} aria-label={label} onChange={(e) => up(k)(e.target.value)} />
        <TextStyleButtons part={k} label={label} />
      </span>
    </Field>
  )
  return (
    <div className="bench-plot-controls">
      <section className="bench-plot-group" aria-label="Chart">
        <h4 className="bench-plot-group-title">Chart</h4>
        <div className="row wrap bench-plot-row bench-plot-row-top">
          <Field label="Chart">{sel('kind', [['bar', 'Bars (mean ± error)'], ['dots', 'Scatter dot plot (mean ± error)'], ['box', 'Box plot'], ['violin', 'Violin plot'],
            ...(canStack ? [['stacked', 'Stacked bars (targets stacked)'] as [string, string]] : [])], 'Chart type')}</Field>
          <Field label="Style">{sel('style', [['color', 'Colour'], ['bw', 'Black & white']], 'Style')}</Field>
          {colours && <div className="field"><span className="field-label">Colours</span>{colours}{coloursHint && <span className="field-hint bench-field-hint">{coloursHint}</span>}</div>}
          {(o.kind === 'bar' || o.kind === 'dots') && <Field label="Error bars">{sel('errBar', [['sd', 'Mean ± SD'], ['sem', 'Mean ± SEM'], ['ci', 'Mean ± 95% CI']], 'Error bars')}</Field>}
          {hasComparisons && <Field label="P-values on the plot">{sel('pvals', [['stars', 'Stars (* ** ***)'], ['exact', 'Exact p'], ['off', 'Hide']], 'P-values')}</Field>}
          {hasComparisons && <label className="check small bench-check" title="Write the test on the figure"><input type="checkbox" checked={o.testNote} onChange={(e) => up('testNote')(e.target.checked)} /> Test on the plot</label>}
        </div>
      </section>
      <section className="bench-plot-group" aria-label="Titles">
        <h4 className="bench-plot-group-title">Titles</h4>
        <div className="bench-plot-grid bench-titles">
          {titleBox('title', 'Plot title', 'e.g. FKBP5 is induced by dexamethasone')}
          {titleBox('yTitle', 'Y axis title', 'automatic')}
          {titleBox('xTitle', 'X axis title', 'none')}
        </div>
      </section>
      <section className="bench-plot-group" aria-label="Text and legend" title="Font, sizes, bold and italic apply to every chart in Flame">
        <h4 className="bench-plot-group-title">Text and legend <span className="bench-plot-group-note">apply to every chart in Flame</span></h4>
        <div className="row wrap bench-plot-row">
          <FontSelect />
          <label className="field">
            <span className="field-label">Text size</span>
            <span className="row" style={{ gap: 6, minHeight: 32 }}>
              <input type="range" min={9} max={22} step={1} value={o.font} aria-label="Text size" onChange={(e) => up('font')(Number(e.target.value))} style={{ width: 100 }} />
              <span className="muted small">{o.font}</span>
            </span>
          </label>
          <Field label="Y tick labels">
            <span className="row bench-title-box" style={{ gap: 4 }}>
              <TextStyleButtons part="yTick" label="Y tick labels" />
            </span>
          </Field>
          <Field label="X tick labels">
            <span className="row bench-title-box" style={{ gap: 4 }}>
              <TextStyleButtons part="xTick" label="X tick labels" />
              <TickAngleSelect />
            </span>
          </Field>
          <Field label="Legend">
            <span className="row bench-title-box" style={{ gap: 4 }}>
              <select className="input input-sm" aria-label="Legend position" title="The groups (the targets in stacked bars). With one gene the groups are named under the bars instead." value={o.legendPos} onChange={(e) => up('legendPos')(e.target.value as PlotOpts['legendPos'])} style={{ width: 'auto' }}>
                {LEGEND_POS.map(([v, l]) => <option key={v} value={v}>{l}</option>)}
              </select>
              {o.legendPos !== 'off' && <TextStyleButtons part="legend" label="Legend" />}
            </span>
          </Field>
        </div>
      </section>
      <button type="button" className={`bench-more-toggle${open ? ' open' : ''}`} aria-expanded={open} onClick={() => setOpen((v) => !v)}>
        <span className="bench-more-chevron" aria-hidden="true">▸</span>
        <span className="bench-more-text">
          <strong>{open ? 'Hide chart options' : 'More chart options'}</strong>
          <span className="muted small">Points and shapes, bar width, error-bar caps, axis range and break, figure size</span>
        </span>
        <span className="bench-more-action">{open ? 'Close' : 'Open'}</span>
      </button>
      {open && (
      <div className="small bench-more-panel stack-sm">
        <div className="stack-sm">
          {!stacked && (<>
            <h5 className="bench-plot-sub">Points</h5>
            <div className="row wrap bench-plot-row">
              <label className="check small bench-check"><input type="checkbox" checked={o.points} onChange={(e) => up('points')(e.target.checked)} /> Show points</label>
              {o.points && <>
                <Field label="Shape">{sel('shape', SHAPES.map((s) => [s.value, s.label]), 'Point shape')}</Field>
                <label className="check small bench-check"><input type="checkbox" checked={o.shapePerGroup} onChange={(e) => up('shapePerGroup')(e.target.checked)} /> A shape per group</label>
                <label className="check small bench-check"><input type="checkbox" checked={o.hollow} onChange={(e) => up('hollow')(e.target.checked)} /> Hollow</label>
                {rng('pointSize', 3, 18, 1, 'Size')}
                {rng('jitter', 0, 1, 0.05, 'Spread')}
              </>}
            </div>
          </>)}
          <h5 className="bench-plot-sub">{(o.kind === 'bar' || o.kind === 'dots') ? 'Bars and error bars' : 'Width'}</h5>
          <div className="row wrap bench-plot-row">
            {rng('width', 0.2, 1, 0.05, stacked ? 'Bar width' : o.kind === 'box' ? 'Box width' : o.kind === 'violin' ? 'Violin width' : 'Bar width')}
            {(o.kind === 'bar' || o.kind === 'dots') && rng('cap', 0, 16, 1, 'Error-bar cap')}
          </div>
          <h5 className="bench-plot-sub">Y axis</h5>
          <div className="row wrap bench-plot-row">
            <Field label="Y from"><input className="input input-sm input-narrow" type="number" step="any" value={o.yMin} placeholder="auto" onChange={(e) => up('yMin')(e.target.value)} /></Field>
            <Field label="Y to"><input className="input input-sm input-narrow" type="number" step="any" value={o.yMax} placeholder="auto" onChange={(e) => up('yMax')(e.target.value)} /></Field>
            <label className="check small bench-check"><input type="checkbox" checked={o.logY} onChange={(e) => up('logY')(e.target.checked)} /> Log scale</label>
            {!stacked && !o.logY && <>
              <Field label="Axis break">{sel('brk', [['off', 'None'], ['auto', 'Automatic'], ['custom', 'From … to …']], 'Axis break')}</Field>
              {o.brk === 'custom' && <>
                <Field label="Break from"><input className="input input-sm input-narrow" type="number" step="any" min={0} value={o.brkFrom} onChange={(e) => up('brkFrom')(e.target.value)} /></Field>
                <Field label="to"><input className="input input-sm input-narrow" type="number" step="any" min={0} value={o.brkTo} onChange={(e) => up('brkTo')(e.target.value)} /></Field>
              </>}
            </>}
          </div>
          <h5 className="bench-plot-sub">Figure size</h5>
          <div className="row wrap bench-plot-row">
            <Field label="Figure width (px)"><input className="input input-sm input-narrow" type="number" min={0} step={10} value={o.figW || ''} placeholder="window" onChange={(e) => up('figW')(Math.max(0, Number(e.target.value) || 0))} /></Field>
            <Field label="Figure height (px)"><input className="input input-sm input-narrow" type="number" min={200} max={1600} step={10} value={hDraft}
              onChange={(e) => setHDraft(e.target.value)} onBlur={commitH} onKeyDown={(e) => { if (e.key === 'Enter') commitH() }} /></Field>
            <span className="muted small align-end">The exported image has this size (PNG at the resolution you pick, or SVG/PDF).</span>
            <button type="button" className="btn btn-ghost btn-sm align-end" onClick={() => set((x) => ({ ...DEFAULT_PLOT, kind: x.kind, title: x.title, yTitle: x.yTitle, xTitle: x.xTitle }))}>Reset style</button>
          </div>
        </div>
      </div>
      )}
    </div>
  )
}

/** The PairPicker's buttons and tick boxes. "Only significant" hides the ns comparisons in every gene / readout
 *  (hideNs is checked per comparison), so a pair that is significant in one row and ns in another keeps only its star.
 *  Ticking a single pair leaves hideNs as it is. */
export const pairActions = {
  all: (x: PlotOpts): PlotOpts => ({ ...x, hideNs: false, hiddenPairs: [] }),
  significant: (x: PlotOpts): PlotOpts => ({ ...x, hideNs: true, hiddenPairs: [] }),
  none: (x: PlotOpts, keys: string[]): PlotOpts => ({ ...x, hiddenPairs: [...keys] }),
  hideNs: (x: PlotOpts, on: boolean): PlotOpts => ({ ...x, hideNs: on }),
  toggle: (x: PlotOpts, key: string, on: boolean): PlotOpts =>
    ({ ...x, hiddenPairs: on ? (x.hiddenPairs ?? []).filter((k) => k !== key) : [...(x.hiddenPairs ?? []).filter((k) => k !== key), key] }),
}

/** Which comparisons are drawn on the figure (the tables and exports keep all of them). Shown above the figure. */
export function PairPicker({ o, set, pairs }: { o: PlotOpts; set: (f: (o: PlotOpts) => PlotOpts) => void; pairs: { key: string; label: string; stars: string }[] }) {
  if (o.pvals === 'off' || !pairs.length) return null
  // stars here: the smallest p of the pair over the rows, so 'ns' means ns in every row
  const nShown = pairs.filter((c) => !(o.hiddenPairs ?? []).includes(c.key) && !(o.hideNs && c.stars === 'ns')).length
  return (

            <details className="bench-pairs">
              <summary className="bench-pairs-summary"><strong>Comparisons on the plot</strong> <span className="bench-pairs-count">({nShown}/{pairs.length} shown{o.hideNs ? ', ns hidden' : ''})</span><span className="muted small"> — click to choose</span></summary>
              <div className="stack-sm">
                <div className="row wrap small">
                  <button type="button" className="btn btn-sm" onClick={() => set(pairActions.all)}>All</button>
                  <button type="button" className="btn btn-sm" onClick={() => set(pairActions.significant)}>Only significant</button>
                  <button type="button" className="btn btn-sm" onClick={() => set((x) => pairActions.none(x, pairs.map((c) => c.key)))}>None</button>
                  <label className="check small"><input type="checkbox" checked={o.hideNs} onChange={(e) => { const on = e.target.checked; set((x) => pairActions.hideNs(x, on)) }} /> Hide ns</label>
                  <span className="muted">Hide ns works per gene or readout. Only the figure changes: the tables and exports keep every comparison.</span>
                </div>
                {pairs.map((c) => (
                  <label key={c.key} className="check small"><input type="checkbox" checked={!(o.hiddenPairs ?? []).includes(c.key)}
                    onChange={(e) => { const on = e.target.checked; set((x) => pairActions.toggle(x, c.key, on)) }} /> {c.label} <span className="muted">({c.stars})</span></label>
                ))}
              </div>
            </details>

  )
}
