import { readFileSync } from 'node:fs'
import { describe, expect, it } from 'vitest'
import infoSrc from './Info.tsx?raw'
import homeSrc from './Home.tsx?raw'

// Vitest empties CSS imports (even ?raw), so the stylesheet is read from disk.
const homeCss = readFileSync(new URL('../styles/home.css', import.meta.url), 'utf8')

const text = (src: string) => src.replace(/<[^>]+>/g, '')

describe('privacy text names every service that receives user data', () => {
  const third = text(infoSrc).split('Third-party services')[1].split('Nothing else is shared')[0]
  it('names where seed genes, pathway searches and microRNAs go', () => {
    expect(third).toMatch(/Seed genes typed in From interactors go to STRING, OmniPath and IntAct\./)
    expect(third).toMatch(/Searches and IDs in From a pathway or GO term go to Reactome, NDEx, QuickGO and the Gene Ontology API \(GO-CAM\)\./)
    expect(third).toMatch(/MicroRNAs pasted in From microRNAs go to miREvidence/)
  })
  it('keeps every sentence of the section short', () => {
    const added = third.slice(third.indexOf('Seed genes typed'))
    for (const s of added.split(/(?<=\.)\s+/)) expect(s.length).toBeLessThan(250)
  })
})

describe('Docker Hub README matches README.md about third parties', () => {
  const readme = (f: string) => readFileSync(new URL(`../../../${f}`, import.meta.url), 'utf8').replace(/\s+/g, ' ')
  it('mentions the Home page video exception in the same words', () => {
    const sentence = 'The only exception is the promotional video on the Home page, which loads YouTube\'s privacy-enhanced player (`youtube-nocookie.com`, allowed by `frame-src`) only after the visitor presses play.'
    expect(readme('README.md')).toContain(sentence)
    expect(readme('README_DOCKERHUB.md')).toContain(sentence)
  })
})

describe('video play button shows keyboard focus', () => {
  it('draws the focus ring on a layer above the poster image, not under it', () => {
    const css = homeCss.replace(/\/\*[\s\S]*?\*\//g, '')
    // An inset shadow on the button itself is painted under the opaque poster <img>.
    expect(css).not.toMatch(/\.hm-video-poster:focus-visible\s*\{[^}]*box-shadow/)
    expect(css).toMatch(/\.hm-video-poster::after\s*\{[^}]*content:\s*''[^}]*position:\s*absolute[^}]*inset:\s*0[^}]*pointer-events:\s*none/)
    expect(css).toMatch(/\.hm-video-poster:focus-visible::after\s*\{[^}]*box-shadow:\s*inset/)
  })
  it('moves focus to the player when the play button is replaced', () => {
    expect(homeSrc).toMatch(/<iframe\s+ref=\{focusOnMount\}/)
    expect(homeSrc).toMatch(/const focusOnMount = \(el: HTMLIFrameElement \| null\) => \{ el\?\.focus\(\) \}/)
  })
})
