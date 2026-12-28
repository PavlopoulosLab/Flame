/** Up / down / not significant at the cut-offs. `inclusive`: genes exactly on a cut-off count (p ≤, |log2FC| ≥), else they do not (p <, |log2FC| >).
 *  Same rule as volcano_points() on the server. A gene without any change (log2FC 0) is never up or down. */
export function volcanoStatus(x: { pvalue: number; logfc: number }, p: number, lfc: number, inclusive: boolean): 'up' | 'down' | 'ns' {
  const size = Math.abs(x.logfc)
  if (x.logfc === 0 || !(inclusive ? x.pvalue <= p && size >= lfc : x.pvalue < p && size > lfc)) return 'ns'
  return x.logfc > 0 ? 'up' : 'down'
}

/** Signs for the cut-offs of a list or plot. Lists saved before the choice existed used < and >. */
export const cutSigns = (inclusive: unknown) => (inclusive === true || Number(inclusive) === 1 ? { p: '≤', above: '≥', below: '≤' } : { p: '<', above: '>', below: '<' })
