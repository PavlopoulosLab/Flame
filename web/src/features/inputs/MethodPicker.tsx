import { useState } from 'react'
import type { AnalyteList } from '../../api/types'
import { ConceptIcon } from '../../components/Icons'

export type InputKind = 'upload' | 'snps' | 'textmining' | 'volcano' | 'reduction' | 'upset' | 'expression' | 'mirna' | 'disease' | 'pubmed' | 'geo' | 'clinvar' | 'tcga' | 'nutrition' | 'bench' | 'variants' | 'interactors' | 'pathway'

export const METHODS: { kind: InputKind; title: string; text: string; needsLists?: number }[] = [
  { kind: 'upload', title: 'Paste or upload IDs', text: 'Gene or protein identifiers, one per line or separated by commas.' },
  { kind: 'volcano', title: 'From a volcano plot', text: 'Upload differential expression results and select the genes you care about.' },
  { kind: 'bench', title: 'Bench Data', text: 'Small lab experiments (qPCR, ELISA, western, viability, reporter, flow cytometry): group the samples, test, plot (bars, dots, box, violin), save the genes.' },
  { kind: 'expression', title: 'From expression data', text: 'Upload a genes × samples matrix: pick co-expressed clusters, lasso a gene map, or compare two groups of samples.' },
  { kind: 'reduction', title: 'From a 2D plot', text: 'Upload UMAP, t-SNE or PCA coordinates and lasso a cluster.' },
  { kind: 'textmining', title: 'From text', text: 'Find gene and protein names in an abstract or any free text, or annotate a whole PDF (genes, chemicals, diseases, tissues…).' },
  { kind: 'interactors', title: 'From interactors', text: 'Partners of your genes in STRING, OmniPath (signalling, with direction) or IntAct (experimental), from one database or several combined.' },
  { kind: 'pathway', title: 'From a pathway or GO term', text: 'All genes of a Reactome pathway, an NDEx network or a Gene Ontology term.' },
  { kind: 'mirna', title: 'From microRNAs', text: 'Paste microRNAs (e.g. hsa-miR-21-5p) and get their target genes: experimentally supported (TarBase, miRTarBase) or predicted (miRDB).' },
  { kind: 'snps', title: 'From SNPs', text: 'Map dbSNP rsIDs (human) to the genes they affect.' },
  { kind: 'disease', title: 'From a disease', text: 'Genes of a disease: Open Targets scores, DisGeNET, OMIM, Orphanet, ClinVar, GWAS Catalog.' },
  { kind: 'pubmed', title: 'From PubMed articles', text: 'Genes linked to articles (PMIDs or a PubMed search), ranked by number of articles.' },
  { kind: 'geo', title: 'From a GEO dataset', text: 'Up- or down-regulated genes of a GEO series (RummaGEO signatures).' },
  { kind: 'nutrition', title: 'From nutrients & foods', text: 'Genes of a nutrient, food compound or food: curated interactions (CTD), bioactivity targets (ChEMBL), enzymes and transporters (UniProt), diet and nutrient GWAS traits.' },
  { kind: 'tcga', title: 'From TCGA', text: 'Cancer genes from TCGA (32 cancer types): most mutated, amplified or deleted, co-expressed with a gene, or different between tumour groups; or import a MAF file.' },
  { kind: 'clinvar', title: 'From ClinVar', text: 'A gene, a condition, rsIDs or ClinVar accessions → variants, their clinical significance and genes.' },
  { kind: 'variants', title: 'From variants or GWAS', text: 'Annotate rsIDs, VCF variants or GWAS results (consequence, frequency, ClinVar, traits), then save the affected genes as a list.' },
  { kind: 'upset', title: 'Combine lists', text: 'Intersections, unique parts and unions of your lists (UpSet plot).', needsLists: 2 },
]

/** The ways to add a list, as a grid of cards (shown on the workspace's Input tab). */
export function MethodGrid({ lists, onPick, disabledAll = false }: { lists: AnalyteList[]; onPick: (k: InputKind) => void; disabledAll?: boolean }) {
  // Short cards: only the icon and name of each way, so that all of them fit on one screen (kept in this browser).
  const [short, setShortState] = useState(() => { try { return localStorage.getItem('flame-short-cards') === '1' } catch { return false } })
  const setShort = (v: boolean) => { setShortState(v); try { localStorage.setItem('flame-short-cards', v ? '1' : '0') } catch { /* storage unavailable */ } }
  return (
    <>
    <label className="check small method-short"><input type="checkbox" checked={short} onChange={(e) => setShort(e.target.checked)} /> Short cards</label>
    <div className={`method-grid${short ? ' short' : ''}`}>
      {METHODS.map((m) => {
        const needsMore = !!m.needsLists && lists.length < m.needsLists
        return (
          <button key={m.kind} className="method-card" disabled={needsMore || disabledAll} onClick={() => onPick(m.kind)} title={short ? (needsMore ? 'Add at least two lists first.' : m.text) : undefined}>
            <ConceptIcon name={m.kind} size={34} />
            <h3>{m.title}</h3>
            {!short && <p>{needsMore ? 'Add at least two lists first.' : m.text}</p>}
          </button>
        )
      })}
    </div>
    </>
  )
}
