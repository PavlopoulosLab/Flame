import { useEffect, useRef, useState } from 'react'
import { api } from '../../api/client'
import type { AnalyteList } from '../../api/types'
import { BusyBar, ErrorNote, Field, Modal, Note, OrganismPicker } from '../../components/ui'
import { DbLogo } from '../../components/DbLogo'
import { plural } from '../../lib/format'
import { GenePicker, type GeneResult } from './FetchInput'

export type PathwayDb = 'reactome' | 'ndex' | 'go'
export type GoEvidence = 'all' | 'manual' | 'experimental'
export interface PathwayHit { id: string; name: string; detail: string; size?: number; species?: string }
export interface GoCamModel { id: string; name: string }

export const PATHWAY_DBS: { id: PathwayDb; label: string; what: string }[] = [
  { id: 'reactome', label: 'Reactome', what: 'Curated pathways of human and model organisms, with the proteins taking part.' },
  { id: 'ndex', label: 'NDEx', what: 'Shared networks and pathways, e.g. WikiPathways. Genes are ranked by their links.' },
  { id: 'go', label: 'Gene Ontology', what: 'Genes annotated to a GO term (QuickGO), or the genes of a GO-CAM model.' },
]

const PLACEHOLDER: Record<PathwayDb, string> = {
  reactome: 'A pathway name or Reactome ID, e.g. apoptosis or R-HSA-109581',
  ndex: 'Keywords or a network UUID, e.g. cell cycle',
  go: 'A GO term or ID, e.g. apoptotic process or GO:0006915',
}
const EXAMPLES: Record<PathwayDb, string> = { reactome: 'apoptosis', ndex: 'cell cycle', go: 'apoptotic process' }
const DB_LABEL: Record<PathwayDb | 'gocam', string> = { reactome: 'Reactome', ndex: 'NDEx', go: 'Gene Ontology', gocam: 'GO-CAM' }

/** The server sends a one-element list as a bare value and missing values as null; always work with an array. */
const asArray = <T,>(v: T | T[] | null | undefined): T[] => (v == null ? [] : Array.isArray(v) ? v : [v])
const str = (v: unknown) => (typeof v === 'string' ? v : typeof v === 'number' ? String(v) : '')

/** Search hits from the server, cleaned: ids are unique, sizes are numbers or absent. */
/** How many results the database found in all (the server shows only the first ones), or null when not known. */
export function hitTotal(r: unknown): number | null {
  const t = (r as { total?: unknown } | null)?.total
  return typeof t === 'number' && Number.isFinite(t) ? t : null
}

export function toHits(raw: unknown): PathwayHit[] {
  const seen = new Set<string>()
  const out: PathwayHit[] = []
  for (const h of asArray((raw as { hits?: unknown } | null)?.hits) as Record<string, unknown>[]) {
    const id = str(h?.id).trim()
    if (!id || seen.has(id)) continue
    seen.add(id)
    const size = typeof h.size === 'number' && Number.isFinite(h.size) ? h.size : undefined
    out.push({ id, name: str(h.name).trim() || id, detail: str(h.detail), size, species: str(h.species) || undefined })
  }
  return out
}

/** GO-CAM models of a GO term, cleaned the same way. */
export function toModels(raw: unknown): GoCamModel[] {
  const seen = new Set<string>()
  return (asArray((raw as { models?: unknown } | null)?.models) as Record<string, unknown>[])
    .map((m) => ({ id: str(m?.id).trim(), name: str(m?.name).trim() }))
    .filter((m) => m.id && !seen.has(m.id) && !!seen.add(m.id))
    .map((m) => ({ ...m, name: m.name || m.id }))
}

export const isGoId = (id: string) => /^GO:\d{7}$/.test(id.trim())

/** Page of a hit at its source. */
export function hitLink(db: PathwayDb, id: string): string {
  const e = id.trim().replace(/[^\w:.-]/g, (c) => encodeURIComponent(c))
  return { reactome: `https://reactome.org/content/detail/${e}`, ndex: `https://www.ndexbio.org/viewer/networks/${e}`, go: `https://www.ebi.ac.uk/QuickGO/term/${e}` }[db]
}

/** NDEx networks carry no reliable species: they are fetched as human (the gene table lets people change it when saving). */
export const effectiveTaxid = (db: PathwayDb, taxid: number) => (db === 'ndex' ? 9606 : taxid)

export const searchBody = (db: PathwayDb, query: string, taxid: number) => ({ database: db, query: query.trim(), organismTaxId: effectiveTaxid(db, taxid) })

export function genesBody(db: PathwayDb | 'gocam', id: string, taxid: number, go: { evidence: GoEvidence; children: boolean }) {
  return { database: db, id, organismTaxId: db === 'gocam' ? taxid : effectiveTaxid(db, taxid), params: db === 'go' ? { evidence: go.evidence, children: go.children } : {} }
}

/** Header of the size column, per database. */
export const sizeLabel = (db: PathwayDb) => ({ reactome: 'Size', ndex: 'Nodes', go: 'Size' }[db])

type View = 'hits' | 'models' | 'genes'

/**
 * Genes of a pathway or GO term: search Reactome, NDEx or the Gene Ontology,
 * pick a result and get its genes. A GO term can also lead to its GO-CAM models.
 */
const GO_EVIDENCE_LABEL: Record<GoEvidence, string> = { all: 'all evidence', manual: 'manual evidence', experimental: 'experimental evidence' }

export function PathwayInput({ title, example, onClose, onCreated }: {
  title: string; example?: boolean; lists: AnalyteList[]; onClose: () => void
  onCreated: (l: AnalyteList, opts?: { enrich?: boolean }) => void
}) {
  const [db, setDb] = useState<PathwayDb>('reactome')
  const [taxid, setTaxid] = useState(9606)
  const [query, setQuery] = useState(example ? EXAMPLES.reactome : '')
  const [evidence, setEvidence] = useState<GoEvidence>('all')
  const [children, setChildren] = useState(true)
  const [busy, setBusy] = useState<string | null>(null)
  const [err, setErr] = useState<unknown>(null)
  const [hits, setHits] = useState<{ db: PathwayDb; query: string; items: PathwayHit[]; total: number | null } | null>(null)
  const [models, setModels] = useState<{ term: PathwayHit; items: GoCamModel[] } | null>(null)
  const [result, setResult] = useState<{ r: GeneResult; title: string; from: PathwayDb | 'gocam' } | null>(null)
  const [view, setView] = useState<View>('hits')
  const [picked, setPicked] = useState<string | null>(null)
  // Each request gets a number; an answer that arrives after the database or organism changed is dropped.
  const seq = useRef(0)
  const reset = () => { seq.current += 1; setHits(null); setModels(null); setResult(null); setView('hits'); setPicked(null); setErr(null); setBusy(null) }

  const call = async <T,>(label: string, path: string, body: Record<string, unknown>) => {
    const n = ++seq.current
    setBusy(label); setErr(null)
    try {
      const r = await api<T>(path, { body })
      return n === seq.current ? r : null
    } catch (e) {
      if (n === seq.current) setErr(e)
      return null
    } finally {
      if (n === seq.current) setBusy(null)
    }
  }

  const canSearch = query.trim().length >= 2 && !busy
  const search = async () => {
    if (query.trim().length < 2) return
    setModels(null); setResult(null); setView('hits'); setPicked(null)
    const r = await call<unknown>(`Searching ${DB_LABEL[db]}`, '/inputs/pathways/search', searchBody(db, query, taxid))
    if (r) setHits({ db, query: query.trim(), items: toHits(r), total: hitTotal(r) })
  }
  useEffect(() => { if (example) search() // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [])

  const getGenes = async (from: PathwayDb | 'gocam', id: string, name: string) => {
    setPicked(id)
    const r = await call<GeneResult>(`Fetching the genes of ${name}`, '/inputs/pathways/genes', genesBody(from, id, taxid, { evidence, children }))
    if (!r) return
    // The GO settings used go with the result (shown above the genes and saved with the list).
    const source = from === 'go' ? `${r.source ?? 'Gene Ontology'} (${GO_EVIDENCE_LABEL[evidence]}, ${children ? 'with' : 'without'} child terms)` : r.source
    setResult({ r: { ...r, source, genes: asArray(r.genes) }, title: r.term || name, from })
    setView('genes')
  }
  const getModels = async (term: PathwayHit) => {
    setPicked(term.id)
    const r = await call<unknown>(`Looking for GO-CAM models of ${term.name}`, '/inputs/pathways/gocam', { goId: term.id })
    if (!r) return
    setModels({ term, items: toModels(r) })
    setView('models')
  }
  // Changing a GO setting makes genes already shown out of date: go back to the terms to fetch them again.
  const goSettingChanged = () => { if (result?.from === 'go') { seq.current += 1; setResult(null); setView('hits'); setBusy(null) } }
  const back = () => { setResult(null); setView(result?.from === 'gocam' && models ? 'models' : 'hits') }

  const hitsDb = hits?.db ?? db
  return (
    <Modal title={title} subtitle="Genes of a Reactome pathway, an NDEx network or a Gene Ontology term." size="xl" onClose={onClose}>
      <div className="stack">
        <fieldset className="db-pick">
          <legend className="field-label">Database</legend>
          <div className="idb-tiles" role="radiogroup" aria-label="Database">
            {PATHWAY_DBS.map((d) => (
              <label key={d.id} className={`idb-tile${db === d.id ? ' on' : ''}`}>
                <input type="radio" name="pathway-db" checked={db === d.id} onChange={() => { setDb(d.id); reset() }} />
                <span><span className="idb-tile-logo"><DbLogo id={d.id} label={d.label} height={30} /></span><span className="muted small idb-tile-what">{d.what}</span></span>
              </label>
            ))}
          </div>
        </fieldset>
        <div className="row wrap">
          {db === 'ndex'
            ? <p className="muted small">NDEx networks are mostly human. You can change the organism when you save the list.</p>
            : <OrganismPicker value={taxid} onChange={(t) => { if (t !== taxid) { setTaxid(t); reset() } }} />}
          {db === 'go' && (
            <>
              <Field label="Evidence">
                <select className="input" value={evidence} onChange={(e) => { setEvidence(e.target.value as GoEvidence); goSettingChanged() }}>
                  <option value="all">All annotations</option>
                  <option value="manual">Manual only (no electronic IEA)</option>
                  <option value="experimental">Experimental only</option>
                </select>
              </Field>
              <label className="check small idb-check"><input type="checkbox" checked={children} onChange={(e) => { setChildren(e.target.checked); goSettingChanged() }} /> Include child terms</label>
            </>
          )}
        </div>
        <div className="row wrap fetch-bar">
          <input className="input" value={query} placeholder={PLACEHOLDER[db]} aria-label="Search" onChange={(e) => setQuery(e.target.value)}
            onKeyDown={(e) => { if (e.key === 'Enter' && canSearch) search() }} />
          <button className="btn btn-primary" disabled={!canSearch} onClick={search}>Search</button>
          {!query && <button className="btn btn-ghost btn-sm" onClick={() => setQuery(EXAMPLES[db])}>Example</button>}
        </div>
        <ErrorNote error={err} />
        {busy && <BusyBar label={busy} expect={15} hint="External databases can take up to a minute to answer." />}

        {view === 'genes' && result && (
          <div className="stack-sm">
            <div className="fetch-back">
              <button className="btn btn-secondary btn-sm" onClick={back}>{result.from === 'gocam' && models ? '← Back to models' : '← Back to results'}</button>
              <span className="small">Genes from: <strong>{result.title}</strong> <span className="muted">({DB_LABEL[result.from]})</span></span>
            </div>
            {result.r.note && <Note kind="warning">{result.r.note}</Note>}
            <GenePicker r={result.r} mode="pathway" onCreated={onCreated} />
          </div>
        )}

        {view === 'models' && models && (
          <div className="stack-sm">
            <div className="fetch-back">
              <button className="btn btn-secondary btn-sm" onClick={() => setView('hits')}>← Back to results</button>
              <span className="small"><DbLogo id="go" height={18} /> GO-CAM models of <strong>{models.term.name}</strong> <span className="muted">({models.term.id})</span></span>
            </div>
            {models.items.length === 0 ? <p className="muted small">No GO-CAM model uses this term.</p> : (
              <div className="table-scroll fetch-table"><table className="table compact">
                <thead><tr><th>Model</th><th>ID</th><th /></tr></thead>
                <tbody>{models.items.map((m) => (
                  <tr key={m.id} className={picked === m.id ? 'selected' : ''}>
                    <td><button className="link-btn" disabled={!!busy} onClick={() => getGenes('gocam', m.id, m.name)}><strong>{m.name}</strong></button></td>
                    <td className="small muted">{m.id}</td>
                    <td><button className="btn btn-secondary btn-sm" disabled={!!busy} onClick={() => getGenes('gocam', m.id, m.name)}>Get genes</button></td>
                  </tr>
                ))}</tbody>
              </table></div>
            )}
          </div>
        )}

        {view === 'hits' && hits && (
          <div className="stack-sm">
            <p className="small">{hits.items.length ? `${plural(hits.items.length, 'result')} for "${hits.query}" in ${DB_LABEL[hits.db]}. Click a name to get its genes.` : `Nothing found for "${hits.query}" in ${DB_LABEL[hits.db]}. Try other words.`}</p>
            {hits.total != null && hits.total > hits.items.length && (
              <Note kind="info">{DB_LABEL[hits.db]} found {hits.total.toLocaleString()} results; only the first {hits.items.length} are shown. Use more specific words, or an ID, to find others.</Note>
            )}
            {hits.items.length > 0 && (
              <div className="table-scroll fetch-table"><table className="table compact">
                <thead><tr><th>Name</th><th>Details</th><th className="num">{sizeLabel(hitsDb)}</th><th>ID</th><th /></tr></thead>
                <tbody>{hits.items.map((h) => (
                  <tr key={h.id} className={picked === h.id ? 'selected' : ''}>
                    <td><button className="link-btn" disabled={!!busy} title="Get the genes" onClick={() => getGenes(hits.db, h.id, h.name)}><strong>{h.name}</strong></button></td>
                    <td className="small muted fetch-desc">{h.detail}{h.species && !h.detail.includes(h.species) ? <>{h.detail ? ' · ' : ''}<em>{h.species}</em></> : null}</td>
                    <td className="num">{h.size ?? ''}</td>
                    <td className="small idb-id"><a href={hitLink(hits.db, h.id)} target="_blank" rel="noopener noreferrer">{h.id} ↗</a></td>
                    <td className="idb-actions">
                      <button className="btn btn-secondary btn-sm" disabled={!!busy} onClick={() => getGenes(hits.db, h.id, h.name)}>Get genes</button>
                      {hits.db === 'go' && isGoId(h.id) && (
                        <button className="btn btn-ghost btn-sm" disabled={!!busy} title="Curated GO-CAM models that use this term" onClick={() => getModels(h)}>GO-CAM models</button>
                      )}
                    </td>
                  </tr>
                ))}</tbody>
              </table></div>
            )}
          </div>
        )}
      </div>
    </Modal>
  )
}
