import { describe, expect, it } from 'vitest'
import infoSrc from './Info.tsx?raw'
import helpSrc from './Help.tsx?raw'

// The page texts, without their JSX tags.
const page = (f: string) => (f === './Info.tsx' ? infoSrc : helpSrc).replace(/<[^>]+>/g, '')

describe('M106: the privacy page lists every service that receives genes', () => {
  it('names NORMA and MyGene.info before "Nothing else is shared"', () => {
    const third = page('./Info.tsx').split('Third-party services')[1].split('Nothing else is shared')[0]
    expect(third).toMatch(/NORMA \(normaviz\.org\)/)
    expect(third).toMatch(/MyGene\.info/)
    // NORMA also gets each term's -log10 p-value (the 'expression' field).
    expect(third).toMatch(/term names and IDs, their p-values and the genes\) goes to NORMA/)
  })
})

describe('X3: Help describes the bench correction across rows as it is done', () => {
  it('says comparisons are corrected across rows and the stars, brackets and gene lists use it', () => {
    const help = page('./Help.tsx')
    expect(help).not.toContain('With several rows, p-values are corrected across rows (Holm, Benjamini–Hochberg FDR, or none).')
    expect(help).toMatch(/is corrected over the rows that make the same comparison/)
    expect(help).toMatch(/stars, the brackets .* and the saved gene lists then use the corrected p-value/)
    expect(help).toMatch(/raw p and the corrected one side by side/)
    // One-sample tests of several groups have no main p per row: each group's test is still corrected over the rows.
    expect(help).toMatch(/except in two-way ANOVA, where nothing is corrected/)
    expect(help).not.toContain('one-sample tests of more than one group')
    expect(help).toMatch(/Each comparison \(or one-sample test of a group\) is corrected over the rows/)
  })
})
