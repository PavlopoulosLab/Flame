import type { AnalyteList } from '../api/types'

/** The background of each list is the measured genes of its own experiment, when Flame knows them. */
export const MEASURED = 'measured'

/** The background Flame keeps for a list: the genes of the table it was picked from (or the ranked list it was split from). */
export const linkedBackground = (l: AnalyteList | undefined, lists: AnalyteList[]) => {
  const bg = l?.meta?.backgroundListId ? lists.find((x) => x.id === l.meta.backgroundListId) : undefined
  return bg && l && bg.organismTaxId === l.organismTaxId && bg.id !== l.id ? bg : undefined
}

/** Lists that do not come from a measurement of the sample (databases, documents, variants): the whole genome suits them. */
const NOT_MEASURED = /^(fetch|mirna|textmining|interactors|pathway|nutrition|snp|variants?|survival-signature)/

/** Why a list tested against the whole genome may give false results, or null when the genome is a fair background for it. */
export function genomeWarning(l: AnalyteList): string | null {
  const method = String(l.meta?.method ?? '')
  if (NOT_MEASURED.test(method)) return null
  if (l.meta?.backgroundNote) return `${String(l.meta.backgroundNote)} It was not used as the background.`
  return ''
}

/** "genome" and list backgrounds mixed among compared runs of one list. */
export function mixedBackgrounds(runs: { listName: string; background?: string; label: string; paradigm?: string }[]): { genome: string[]; own: string[] } | null {
  const ora = runs.filter((r) => r.paradigm !== 'GSEA' && r.background)
  for (const name of new Set(ora.map((r) => r.listName))) {
    const same = ora.filter((r) => r.listName === name)
    const genome = same.filter((r) => r.background === 'genome'), own = same.filter((r) => r.background !== 'genome')
    if (genome.length && own.length) return { genome: genome.map((r) => r.label), own: own.map((r) => r.label) }
  }
  return null
}
