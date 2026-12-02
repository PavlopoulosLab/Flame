import { useEffect, useState } from 'react'
import { api } from '../../api/client'
import type { AnalyteList } from '../../api/types'
import { BusyBar, ErrorNote, Field, Modal, Note, OrganismPicker } from '../../components/ui'
import { DbLogo } from '../../components/DbLogo'
import { plural } from '../../lib/format'
import { saveXlsx } from '../../lib/xlsx'
import { GenePicker, type FGene, type GeneResult } from './FetchInput'

export type InteractorDb = 'string' | 'omnipath' | 'intact'

export const INTERACTOR_DBS: { id: InteractorDb; label: string; what: string }[] = [
  { id: 'string', label: 'STRING', what: 'Functional and physical partners, scored by evidence channel.' },
  { id: 'omnipath', label: 'OmniPath', what: 'Directed, signed signalling partners from curated resources.' },
  { id: 'intact', label: 'IntAct', what: 'Experimentally detected partners, with MI-scores.' },
]
export const STRING_CHANNELS: { id: string; label: string }[] = [
  { id: 'neighborhood', label: 'Neighbourhood' }, { id: 'fusion', label: 'Gene fusion' }, { id: 'cooccurrence', label: 'Co-occurrence' },
  { id: 'coexpression', label: 'Co-expression' }, { id: 'experiments', label: 'Experiments' }, { id: 'database', label: 'Databases' },
  { id: 'textmining', label: 'Text mining' },
]
export const STRING_CONFIDENCE: { value: number; label: string }[] = [
  { value: 0.15, label: 'Low (0.15)' }, { value: 0.4, label: 'Medium (0.4)' }, { value: 0.7, label: 'High (0.7)' }, { value: 0.9, label: 'Highest (0.9)' },
]
export const OMNIPATH_DATASETS: { id: string; label: string }[] = [
  { id: 'omnipath', label: 'OmniPath core' }, { id: 'pathwayextra', label: 'Pathways extra' }, { id: 'kinaseextra', label: 'Kinase–substrate' },
  { id: 'ligrecextra', label: 'Ligand–receptor' }, { id: 'collectri', label: 'CollecTRI TF–target' }, { id: 'dorothea', label: 'DoRothEA TF–target' },
]
/** OmniPath covers human, mouse and rat only. */
export const OMNIPATH_TAXA = [9606, 10090, 10116]
export const MAX_SEEDS = 200

export interface InteractorSettings {
  databases: InteractorDb[]
  taxid: number
  includeSeeds: boolean
  string: { score: number; networkType: 'functional' | 'physical'; channels: string[]; limit: number }
  omnipath: { datasets: string[]; direction: 'both' | 'upstream' | 'downstream'; limit: number }
  intact: { minScore: number; limit: number }
}

export const DEFAULT_SETTINGS: InteractorSettings = {
  databases: ['string'],
  taxid: 9606,
  includeSeeds: false,
  string: { score: 0.4, networkType: 'functional', channels: STRING_CHANNELS.map((c) => c.id), limit: 50 },
  omnipath: { datasets: ['omnipath'], direction: 'both', limit: 500 },
  intact: { minScore: 0.45, limit: 1000 },
}

export interface Interaction { seed: string; partner: string; database: string; score?: number | null; direction?: string; sign?: string; evidence?: string }
export type InteractorsResult = GeneResult & { interactions: Interaction[]; seedsFound: string[]; seedsMissing: string[] }

/** The server sends a one-element vector as a bare value; always work with an array. */
export const asArray = <T,>(v: T | T[] | null | undefined): T[] => (v == null ? [] : Array.isArray(v) ? v : [v])

/** Seed genes typed or pasted: split on spaces, commas, semicolons and new lines; first spelling of each kept. */
export function splitSeeds(text: string): string[] {
  const seen = new Set<string>()
  const out: string[] = []
  for (const s of text.split(/[\s,;]+/)) {
    const g = s.trim()
    if (g && !seen.has(g)) { seen.add(g); out.push(g) }
  }
  return out
}

const clamp = (x: number, lo: number, hi: number, fallback: number) => (Number.isFinite(x) ? Math.min(hi, Math.max(lo, x)) : fallback)

export const omnipathCovers = (taxid: number) => OMNIPATH_TAXA.includes(taxid)

/** The databases that will be asked: OmniPath drops out for organisms it does not cover; STRING needs a channel. */
export function activeDatabases(s: InteractorSettings): InteractorDb[] {
  return s.databases.filter((d) => (d === 'omnipath' ? omnipathCovers(s.taxid) && s.omnipath.datasets.length > 0 : d === 'string' ? s.string.channels.length > 0 : true))
}

/** Why the Fetch button is off, or null when the request can go. */
export function fetchProblem(seeds: string[], s: InteractorSettings): string | null {
  if (!seeds.length) return 'Type or paste at least one gene.'
  if (seeds.length > MAX_SEEDS) return `Use at most ${MAX_SEEDS} genes (you have ${seeds.length}).`
  if (!s.databases.length) return 'Tick at least one database.'
  if (s.databases.includes('string') && !s.string.channels.length) return 'Tick at least one STRING evidence channel.'
  if (s.databases.includes('omnipath') && omnipathCovers(s.taxid) && !s.omnipath.datasets.length) return 'Tick at least one OmniPath dataset.'
  if (!activeDatabases(s).length) return 'OmniPath covers human, mouse and rat. Choose one of these, or tick another database.'
  return null
}

/** Body of POST /inputs/interactors (numbers clamped to the ranges the server accepts; settings only for the databases asked). */
export function interactorsBody(seeds: string[], s: InteractorSettings) {
  const databases = activeDatabases(s)
  const params: Record<string, unknown> = {}
  if (databases.includes('string')) params.string = {
    score: clamp(s.string.score, 0, 1, 0.4), networkType: s.string.networkType, channels: s.string.channels,
    limit: Math.round(clamp(s.string.limit, 1, 500, 50)),
  }
  if (databases.includes('omnipath')) params.omnipath = {
    datasets: s.omnipath.datasets, direction: s.omnipath.direction, limit: Math.round(clamp(s.omnipath.limit, 1, 2000, 500)),
  }
  if (databases.includes('intact')) params.intact = {
    minScore: clamp(s.intact.minScore, 0, 1, 0.45), limit: Math.round(clamp(s.intact.limit, 50, 5000, 1000)),
  }
  return { genes: seeds, databases, organismTaxId: s.taxid, params, includeSeeds: s.includeSeeds }
}

/** Arrays the server may have sent as bare values (one element) or left out. */
export function normalizeResult(raw: InteractorsResult): InteractorsResult {
  const genes: FGene[] = asArray(raw.genes).map((g) => ({ ...g, from: g.from == null ? undefined : asArray(g.from as string[] | string), value: g.value ?? undefined, q: g.q ?? undefined }))
  return {
    ...raw, genes,
    interactions: asArray(raw.interactions), seedsFound: asArray(raw.seedsFound), seedsMissing: asArray(raw.seedsMissing),
    note: raw.note || undefined, link: raw.link || undefined, valueLabel: raw.valueLabel || undefined, defaultTop: raw.defaultTop ?? undefined,
  }
}

const DB_LABEL: Record<string, string> = Object.fromEntries(INTERACTOR_DBS.map((d) => [d.id, d.label]))
export const dbLabel = (db: string) => DB_LABEL[db.toLowerCase()] ?? db

/** "upstream · activation", "downstream", "inhibition" or "" for an interaction row. */
export function directionText(row: Pick<Interaction, 'direction' | 'sign'>): string {
  return [row.direction, row.sign].filter((x) => !!x).join(' · ')
}

export const scoreText = (x: number | null | undefined) => (typeof x !== 'number' ? '' : Number.isInteger(x) ? String(x) : x.toFixed(3))

/** "Partners found for 2 of 3 genes." plus the genes without any. */
export function seedsLine(found: string[], missing: string[]): string {
  const n = found.length + missing.length
  if (!n) return ''
  const head = `Partners found for ${found.length} of ${plural(n, 'gene')}.`
  if (!missing.length) return head
  const shown = missing.slice(0, 20).join(', ')
  return `${head} None for ${shown}${missing.length > 20 ? ` and ${missing.length - 20} more` : ''}.`
}

const INTERACTION_ROWS = 300

/**
 * Genes that interact with the user's seed genes, from STRING, OmniPath and
 * IntAct (live APIs). Several databases are merged and ranked by how many of
 * them list each partner.
 */
export function InteractorsInput({ title, example, lists, onClose, onCreated }: {
  title: string; example?: boolean; lists: AnalyteList[]; onClose: () => void
  onCreated: (l: AnalyteList, opts?: { enrich?: boolean }) => void
}) {
  const [text, setText] = useState(example ? 'TP53 MDM2' : '')
  const [s, setS] = useState<InteractorSettings>(DEFAULT_SETTINGS)
  const [listId, setListId] = useState('')
  const [busy, setBusy] = useState<string | null>(null)
  const [err, setErr] = useState<unknown>(null)
  const [result, setResult] = useState<InteractorsResult | null>(null)
  const seeds = splitSeeds(text)
  const problem = fetchProblem(seeds, s)
  const set = <K extends keyof InteractorSettings>(k: K, v: InteractorSettings[K]) => setS((cur) => ({ ...cur, [k]: v }))
  const setIn = <K extends 'string' | 'omnipath' | 'intact'>(k: K, patch: Partial<InteractorSettings[K]>) => setS((cur) => ({ ...cur, [k]: { ...cur[k], ...patch } }))
  const toggle = <T,>(arr: T[], x: T) => (arr.includes(x) ? arr.filter((y) => y !== x) : [...arr, x])

  const run = async (seedList = seeds, settings = s) => {
    if (fetchProblem(seedList, settings) || busy) return
    const names = activeDatabases(settings).map(dbLabel).join(', ')
    setBusy(`Fetching interactors from ${names}`); setErr(null); setResult(null)
    try { setResult(normalizeResult(await api<InteractorsResult>('/inputs/interactors', { body: interactorsBody(seedList, settings) }))) }
    catch (e) { setErr(e) } finally { setBusy(null) }
  }
  useEffect(() => { if (example) run() // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [])

  const pickList = async (id: string) => {
    setListId(id)
    if (!id) return
    const l = lists.find((x) => x.id === id)
    setErr(null)
    try {
      const d = await api<{ ids: string[] | string }>(`/lists/${encodeURIComponent(id)}`)
      setText(asArray(d.ids).join('\n'))
      if (l?.organismTaxId) set('taxid', l.organismTaxId)
    } catch (e) { setErr(e) }
  }

  const onlyString = s.databases.length === 1 && s.databases[0] === 'string'
  const omniOff = !omnipathCovers(s.taxid)
  return (
    <Modal title={title} subtitle="Genes that interact with your genes, from STRING, OmniPath and IntAct." size="xl" onClose={onClose}>
      <div className="stack">
        <div className="row wrap fetch-bar">
          <textarea className="input" rows={3} value={text} placeholder="Gene symbols or UniProt IDs, e.g. TP53 EGFR MDM2" aria-label="Seed genes" onChange={(e) => setText(e.target.value)} />
          <div className="stack-sm">
            <button className="btn btn-primary" disabled={!!problem || !!busy} title={problem ?? undefined} onClick={() => run()}>Fetch</button>
            {!text && <button className="btn btn-ghost btn-sm" onClick={() => setText('TP53 MDM2')}>Example</button>}
          </div>
        </div>
        <div className="row wrap">
          {lists.length > 0 && (
            <Field label="or use one of your lists">
              <select className="input" value={listId} onChange={(e) => pickList(e.target.value)}>
                <option value="">Choose a list</option>
                {lists.map((l) => <option key={l.id} value={l.id}>{l.name} ({plural(l.size, 'ID')})</option>)}
              </select>
            </Field>
          )}
          <OrganismPicker value={s.taxid} onChange={(t) => set('taxid', t)} tool={onlyString ? 'STRING' : undefined} />
        </div>
        <span className="muted small">{plural(seeds.length, 'gene')}{seeds.length > MAX_SEEDS ? ` (at most ${MAX_SEEDS})` : ''}</span>

        <fieldset className="db-pick">
          <legend className="field-label">Databases</legend>
          <div className="idb-dbs">
            {INTERACTOR_DBS.map((d) => {
              const on = s.databases.includes(d.id)
              const off = d.id === 'omnipath' && omniOff
              return (
                <div key={d.id} className={`idb-db${on ? ' on' : ''}${off ? ' off' : ''}`}>
                  <label className="check">
                    <input type="checkbox" checked={on} onChange={() => set('databases', toggle(s.databases, d.id))} /> <DbLogo id={d.id} label={d.label} height={30} />
                  </label>
                  <span className="muted small">{d.what}</span>
                  {on && off && <p className="small idb-warn">OmniPath covers human, mouse and rat. It is skipped for this organism.</p>}
                  {on && !off && d.id === 'string' && (
                    <div className="idb-settings">
                      <div className="row wrap">
                        <Field label="Confidence">
                          <select className="input input-sm" value={s.string.score} onChange={(e) => setIn('string', { score: Number(e.target.value) })}>
                            {STRING_CONFIDENCE.map((c) => <option key={c.value} value={c.value}>{c.label}</option>)}
                          </select>
                        </Field>
                        <Field label="Network">
                          <select className="input input-sm" value={s.string.networkType} onChange={(e) => setIn('string', { networkType: e.target.value as 'functional' | 'physical' })}>
                            <option value="functional">Functional</option><option value="physical">Physical</option>
                          </select>
                        </Field>
                        <Field label="Partners per gene">
                          <input className="input input-sm input-narrow" type="number" min={1} max={500} value={s.string.limit} onChange={(e) => setIn('string', { limit: Number(e.target.value) })} />
                        </Field>
                      </div>
                      <span className="field-label">Evidence channels</span>
                      <div className="row wrap idb-checks">
                        {STRING_CHANNELS.map((c) => (
                          <label key={c.id} className="check small">
                            <input type="checkbox" checked={s.string.channels.includes(c.id)} onChange={() => setIn('string', { channels: toggle(s.string.channels, c.id) })} /> {c.label}
                          </label>
                        ))}
                      </div>
                      {s.string.channels.length === 0 && <p className="small idb-warn">Tick at least one channel.</p>}
                    </div>
                  )}
                  {on && !off && d.id === 'omnipath' && (
                    <div className="idb-settings">
                      <span className="field-label">Datasets</span>
                      <div className="row wrap idb-checks">
                        {OMNIPATH_DATASETS.map((x) => (
                          <label key={x.id} className="check small">
                            <input type="checkbox" checked={s.omnipath.datasets.includes(x.id)} onChange={() => setIn('omnipath', { datasets: toggle(s.omnipath.datasets, x.id) })} /> {x.label}
                          </label>
                        ))}
                      </div>
                      {s.omnipath.datasets.length === 0 && <p className="small idb-warn">Tick at least one dataset.</p>}
                      {s.taxid !== 9606 && <p className="small muted">For mouse and rat, OmniPath uses its own symbols (Tp53, not Trp53). A UniProt ID always works.</p>}
                      <div className="row wrap">
                        <Field label="Direction">
                          <select className="input input-sm" value={s.omnipath.direction} onChange={(e) => setIn('omnipath', { direction: e.target.value as InteractorSettings['omnipath']['direction'] })}>
                            <option value="both">Both</option>
                            <option value="upstream">Upstream regulators of my genes</option>
                            <option value="downstream">Downstream targets of my genes</option>
                          </select>
                        </Field>
                        <Field label="Most partners">
                          <input className="input input-sm input-narrow" type="number" min={1} max={2000} value={s.omnipath.limit} onChange={(e) => setIn('omnipath', { limit: Number(e.target.value) })} />
                        </Field>
                      </div>
                    </div>
                  )}
                  {on && d.id === 'intact' && (
                    <div className="idb-settings">
                      <div className="row wrap">
                        <Field label="Lowest MI-score">
                          <input className="input input-sm input-narrow" type="number" min={0} max={1} step={0.05} value={s.intact.minScore} onChange={(e) => setIn('intact', { minScore: Number(e.target.value) })} />
                        </Field>
                        <Field label="Records to read">
                          <input className="input input-sm input-narrow" type="number" min={50} max={5000} step={50} value={s.intact.limit} onChange={(e) => setIn('intact', { limit: Number(e.target.value) })} />
                        </Field>
                      </div>
                    </div>
                  )}
                </div>
              )
            })}
          </div>
        </fieldset>
        <label className="check small">
          <input type="checkbox" checked={s.includeSeeds} onChange={(e) => set('includeSeeds', e.target.checked)} /> Include my seed genes in the list
        </label>
        {problem && seeds.length > 0 && <p className="muted small">{problem}</p>}

        <ErrorNote error={err} />
        {busy && <BusyBar label={busy} expect={20} hint="External databases can take up to a minute to answer." />}
        {result && (
          <>
            {seedsLine(result.seedsFound, result.seedsMissing) && <p className="small">{seedsLine(result.seedsFound, result.seedsMissing)}</p>}
            {result.note && <Note kind="warning">{result.note}</Note>}
            {result.interactions.length > 0 && <InteractionTable rows={result.interactions} />}
            <GenePicker r={result} mode="interactors" onCreated={onCreated} />
          </>
        )}
      </div>
    </Modal>
  )
}

function InteractionTable({ rows }: { rows: Interaction[] }) {
  const exportRows = () => saveXlsx([{ name: 'Interactions', rows: rows.map((r) => ({
    Seed: r.seed, Partner: r.partner, Database: dbLabel(r.database ?? ''), Score: r.score ?? '', Direction: r.direction ?? '', Sign: r.sign ?? '', Evidence: r.evidence ?? '',
  })) }], 'flame_interactions.xlsx')
  return (
    <details className="stack-sm idb-interactions">
      <summary className="small">Interactions ({rows.length.toLocaleString()})</summary>
      <div className="row between wrap">
        <span className="muted small">{rows.length > INTERACTION_ROWS ? `First ${INTERACTION_ROWS} shown. The Excel file has all of them.` : 'Each row is one interaction found.'}</span>
        <button className="btn btn-ghost btn-sm" onClick={exportRows}>Excel</button>
      </div>
      <div className="table-scroll fetch-table"><table className="table compact">
        <thead><tr><th>Seed</th><th>Partner</th><th>Database</th><th className="num">Score</th><th>Direction / sign</th><th>Evidence</th></tr></thead>
        <tbody>{rows.slice(0, INTERACTION_ROWS).map((r, i) => (
          <tr key={`${r.seed}|${r.partner}|${r.database}|${i}`}>
            <td>{r.seed}</td><td>{r.partner}</td><td className="small">{dbLabel(r.database ?? '')}</td>
            <td className="num">{scoreText(r.score)}</td><td className="small">{directionText(r)}</td><td className="small muted">{r.evidence}</td>
          </tr>
        ))}</tbody>
      </table></div>
    </details>
  )
}
