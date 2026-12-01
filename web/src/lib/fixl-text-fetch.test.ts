import { describe, expect, it } from 'vitest'
import { gridToText, parseGrid, pasteInto } from './delimited'

describe('L59: pasting past the rows shown in a long table', () => {
  const text = ['gene\tv', ...Array.from({ length: 1000 }, (_, i) => `G${i}\t${i}`)].join('\n') + '\n'
  it('overwrites the kept rows instead of inserting new ones ahead of them', () => {
    const g = parseGrid(text, undefined, 300)!
    expect(g.rows).toHaveLength(300)
    // rows 298 to 302 (0-based, header is row 0): G297 to G301
    const out = gridToText(pasteInto(g, 298, 0, 'A\t1\nB\t2\nC\t3\nD\t4\nE\t5\n'))
    const lines = out.trimEnd().split('\n')
    expect(lines).toHaveLength(1001)
    expect(lines.slice(296, 305)).toEqual(['G295\t295', 'G296\t296', 'A\t1', 'B\t2', 'C\t3', 'D\t4', 'E\t5', 'G302\t302', 'G303\t303'])
    expect(lines[1000]).toBe('G999\t999')
  })
  it('keeps the rest unchanged for a paste inside the rows shown', () => {
    const g = parseGrid(text, undefined, 300)!
    const out = pasteInto(g, 1, 1, 'x\ny\n')
    expect(out.rows).toHaveLength(300)
    expect(out.rest).toBe(g.rest)
  })
  it('grows a short table as before', () => {
    const out = pasteInto(parseGrid('a\tb\n1\t2')!, 1, 1, '5\t6\n7\t8\n')
    expect(out.rows).toEqual([['a', 'b', ''], ['1', '5', '6'], ['', '7', '8']])
  })
})
