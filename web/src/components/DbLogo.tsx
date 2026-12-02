import { useState } from 'react'
import { asset } from '../api/client'

/**
 * Official logos of the databases Flame queries (downloaded from each resource's own
 * website, see public/logos/README.md). They only identify the resources and remain
 * the property of their owners. `mark` is true for a logo that already spells the
 * name (a wordmark), so the visible name can be left out next to it; the name is
 * always the image's alt text. Resources without a usable logo get a text badge.
 */
interface DbInfo { name: string; src?: string; mark?: boolean; bg?: string }

const DB = (f: string) => `/logos/db/${f}`
/** ClinVar, GEO and NCBI Gene carry the NCBI header logo (white), shown on the NCBI header colour. */
const NCBI_BLUE = '#20558a'
export const DB_LOGOS: Record<string, DbInfo> = {
  string: { name: 'STRING', src: '/logos/string.svg', mark: true },
  omnipath: { name: 'OmniPath', src: DB('omnipath.png') },   // its lettering is too small to read at tile size
  intact: { name: 'IntAct', src: DB('intact.png'), mark: true, bg: '#007c82' },   // white logo on IntAct's own colour (in the file)
  reactome: { name: 'Reactome', src: '/logos/reactome.png', mark: true },
  ndex: { name: 'NDEx', src: DB('ndex.png') },
  go: { name: 'Gene Ontology', src: DB('go.png'), mark: true },
  opentargets: { name: 'Open Targets', src: DB('opentargets.png'), mark: true },
  disgenet: { name: 'DisGeNET', src: DB('disgenet.png'), mark: true },
  omim: { name: 'OMIM' },
  orphanet: { name: 'Orphanet' },
  clinvar: { name: 'ClinVar', src: DB('ncbi.png'), bg: NCBI_BLUE },
  jensen: { name: 'Jensen DISEASES' },
  gwas: { name: 'GWAS Catalog', src: DB('gwascatalog.png') },
  pubmed: { name: 'PubMed', src: DB('pubmed.png'), mark: true },
  ncbigene: { name: 'NCBI Gene', src: DB('ncbi.png'), bg: NCBI_BLUE },
  geo: { name: 'GEO', src: DB('ncbi.png'), bg: NCBI_BLUE },
  rummageo: { name: 'RummaGEO', src: DB('rummageo.png') },
  tarbase: { name: 'TarBase', src: DB('tarbase.png'), mark: true },
  mirtarbase: { name: 'miRTarBase' },
  mirdb: { name: 'miRDB', src: DB('mirdb.png'), mark: true },
  mirevidence: { name: 'miREvidence', src: DB('mirevidence.png') },
  ctd: { name: 'CTD' },
  chembl: { name: 'ChEMBL', src: DB('chembl.png') },
  uniprot: { name: 'UniProt', src: DB('uniprot.png'), mark: true },
  lincs: { name: 'LINCS L1000', src: DB('lincs.png') },
  chea3: { name: 'ChEA3', src: DB('chea3.png'), bg: '#333333' },   // white logo, shown on a dark chip
  kea3: { name: 'KEA3', src: DB('kea3.png') },
  x2k: { name: 'X2K', src: DB('x2k.png'), mark: true },
  msigdb: { name: 'MSigDB', src: DB('msigdb.png'), mark: true },
  cbioportal: { name: 'cBioPortal', src: DB('cbioportal.png'), mark: true },
}

const ALIASES: Record<string, string> = {
  geneontology: 'go', quickgo: 'go', gocam: 'go', opentarget: 'opentargets', jensendiseases: 'jensen', diseases: 'jensen',
  gwascatalog: 'gwas', gwastraits: 'gwas', lincsl1000: 'lincs', l1000: 'lincs', geostudies: 'rummageo', kea3x2k: 'kea3',
  stringdb: 'string', tcga: 'cbioportal', chembltargets: 'chembl',
}

/** The logo key of a database or tool name ("Open Targets", "GWAS Catalog", "LINCS L1000"…), or undefined. */
export function dbKey(id: string): string | undefined {
  const k = id.toLowerCase().replace(/[^a-z0-9]/g, '')
  if (DB_LOGOS[k]) return k
  return ALIASES[k]
}

/**
 * A database's logo, `height` px high. `name`: 'auto' shows the name next to logos that do
 * not spell it, 'always' next to every logo (check lists), 'never' leaves it to the alt text.
 */
export function DbLogo({ id, height = 18, name = 'auto', label, className = '' }: {
  id: string; height?: number; name?: 'auto' | 'always' | 'never'; label?: string; className?: string
}) {
  const [failed, setFailed] = useState(false)
  const key = dbKey(id)
  const info = key ? DB_LOGOS[key] : undefined
  const text = label ?? info?.name ?? id
  if (!info?.src || failed) {
    return <span className={`db-logo db-badge ${className}`} style={{ minHeight: height, fontSize: Math.max(10, Math.min(14, height * 0.5)) }}>{text}</span>
  }
  const showName = name === 'always' || (name === 'auto' && !info.mark)
  return (
    <span className={`db-logo ${className}`}>
      <img className={`db-logo-img${info.bg ? ' has-bg' : ''}`} src={asset(info.src)} alt={showName ? '' : text} title={text}
        style={{ height, ...(info.bg ? { background: info.bg } : {}) }} loading="lazy" decoding="async" onError={() => setFailed(true)} />
      {showName && <span className="db-logo-name">{text}</span>}
    </span>
  )
}

/** A line naming the databases a card reads from, with their logos ("Data from: [PubMed] [NCBI Gene]"). */
export function DbSources({ ids, label = 'Data from', height = 22 }: { ids: string[]; label?: string; height?: number }) {
  return (
    <p className="db-sources muted small">
      <span>{label}</span>
      {ids.map((id) => <DbLogo key={id} id={id} height={height} />)}
    </p>
  )
}
