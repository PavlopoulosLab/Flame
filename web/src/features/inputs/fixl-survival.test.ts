import { describe, expect, it, vi } from 'vitest'

// The panels pull in plotly, which needs a browser; the helpers under test do not.
vi.mock('plotly.js-dist-min', () => ({ default: {} }))
import { currentKm, keepKmCol, percentCommit, percentTyped } from './SurvivalPanel'
import { pickMaf } from './TcgaInput'
import { requestGate } from './kmExport'
import survivalSrc from './SurvivalPanel.tsx?raw'
import tcgaSrc from './TcgaInput.tsx?raw'

describe('L10: the Top % field can be typed', () => {
  it('typing 1 then 10 gives 10, not 5 then 50', () => {
    let percent = 25
    for (const draft of ['1', '10']) { const n = percentTyped(draft); if (n != null) percent = n }
    expect(percent).toBe(10)
    expect(percentTyped('1')).toBeNull()
    expect(percentTyped('')).toBeNull()
    expect(percentTyped('95')).toBe(95)
    expect(percentTyped('100')).toBeNull()
  })
  it('leaving the field clamps the draft, and an empty field keeps the last value', () => {
    expect(percentCommit('1', 25)).toBe(5)
    expect(percentCommit('100', 10)).toBe(95)
    expect(percentCommit('', 30)).toBe(30)
    expect(percentCommit('40', 25)).toBe(40)
  })
  it('the field holds the draft text and commits on blur', () => {
    expect(survivalSrc).toMatch(/value=\{percentText\}/)
    expect(survivalSrc).toMatch(/onBlur=\{\(\) => \{ const n = percentCommit\(percentText, percent\)/)
    expect(survivalSrc).not.toMatch(/Number\(e\.target\.value\) \|\| 25/)
  })
})

describe('L11: KM curves are shown only for the settings they were computed for', () => {
  const km = { r: 'curves for 25%', key: 'k25' }
  it('a result for another key is hidden while the new one loads', () => {
    expect(currentKm(km, true, 'k25')).toBe('curves for 25%')
    expect(currentKm(km, true, 'k30')).toBeNull()
    expect(currentKm(km, false, 'k25')).toBeNull()
    expect(currentKm(null, true, 'k25')).toBeNull()
  })
  it('the panel uses it', () => {
    expect(survivalSrc).toMatch(/const kmRes = currentKm\(km, kmReady, kmKey\)/)
  })
})

describe('L23: the KM column is reset when a new survival table lacks it', () => {
  const c = { columns: ['OS_MONTHS', 'OS_STATUS', 'ajcc_pathologic_stage'], timeColumn: 'OS_MONTHS', eventColumn: 'OS_STATUS' }
  it('drops a column the new table does not have, keeps one it has', () => {
    expect(keepKmCol('STAGE', c)).toBe('')
    expect(keepKmCol('ajcc_pathologic_stage', c)).toBe('ajcc_pathologic_stage')
    expect(keepKmCol('OS_STATUS', c)).toBe('')                       // not offered in the Column menu
    expect(keepKmCol('', c)).toBe('')
  })
  it('the [clinical] effect applies it, and no KM request is sent before the columns are known', () => {
    expect(survivalSrc).toMatch(/setStrataCol\(''\); setKmCol\(\(k\) => keepKmCol\(k, c\)\)/)
    expect(survivalSrc).toMatch(/const kmReady = !!cols && /)
  })
})

describe('L15: a failed MAF read drops the previous file', () => {
  const sink = () => ({ setText: vi.fn(), setFileName: vi.fn(), onResult: vi.fn(), setErr: vi.fn() })
  it('an oversized file: no new name, old text and genes cleared, error kept', async () => {
    const s = sink()
    await pickMaf({ name: 'b.maf', size: 400 * 1024 * 1024 } as File, s)
    expect(s.setFileName).not.toHaveBeenCalledWith('b.maf')
    expect(s.setText).toHaveBeenCalledWith(null)
    expect(s.onResult).toHaveBeenCalledWith(null)
    expect(s.setErr).toHaveBeenCalledWith(expect.any(Error))
  })
  it('a corrupt .gz is handled the same way', async () => {
    const s = sink()
    await pickMaf(new File([new Uint8Array([0x1f, 0x8b, 1, 2, 3, 4])], 'b.maf.gz'), s)
    expect(s.setFileName).not.toHaveBeenCalledWith('b.maf.gz')
    expect(s.setText).toHaveBeenCalledWith(null)
    expect(s.onResult).toHaveBeenCalledWith(null)
    expect(s.setErr).toHaveBeenCalled()
  })
  it('a good file sets its name and text', async () => {
    const s = sink()
    await pickMaf(new File(['Hugo_Symbol\tTumor_Sample_Barcode\nTP53\tS1\n'], 'a.maf'), s)
    expect(s.setFileName).toHaveBeenCalledWith('a.maf')
    expect(s.setText).toHaveBeenCalledWith('Hugo_Symbol\tTumor_Sample_Barcode\nTP53\tS1\n')
    expect(s.setErr).not.toHaveBeenCalled()
  })
})

describe('L25: a TCGA result for an earlier selection is dropped', () => {
  it('a change of cancer type or query while a request runs makes it stale', () => {
    const g = requestGate()
    const id = g.next()                       // 'Get genes' for BRCA
    g.drop()                                  // the [study, query] effect: LUAD chosen
    expect(g.isCurrent(id)).toBe(false)
  })
  it('run() and the groups loader check before setting state', () => {
    expect(tcgaSrc).toMatch(/useEffect\(\(\) => \{ gate\.drop\(\); setResult\(null\) \}, \[gate, study, query\]\)/)
    expect(tcgaSrc).toMatch(/const id = gate\.next\(\)/)
    expect(tcgaSrc).toMatch(/if \(r && gate\.isCurrent\(id\)\) setResult\(/)
    expect(tcgaSrc).toMatch(/if \(!r \|\| !live\) return/)
    expect(tcgaSrc).toMatch(/return \(\) => \{ live = false \}/)
  })
})
