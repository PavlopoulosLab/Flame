import { useState } from 'react'
import { getChartText } from './chartText'
import type { Options } from 'vis-network/peer'

/**
 * Display options for vis-network graphs: layout engine (precomputed, live
 * physics with one of vis-network's solvers, or hierarchical), node and edge
 * visuals, and interaction. Kept per browser session.
 */
export type NetworkEngine = 'precomputed' | 'barnesHut' | 'forceAtlas2Based' | 'repulsion' | 'hierarchicalRepulsion' | 'hierarchical'
export type EdgeCurve = 'straight' | 'dynamic' | 'continuous' | 'discrete' | 'curvedCW' | 'curvedCCW' | 'cubicBezier' | 'diagonalCross' | 'straightCross' | 'horizontal' | 'vertical'

export interface NetworkStyle {
  engine: NetworkEngine
  spacing: number               // 0.5–3: spring length / node distance multiplier
  freeze: boolean               // stop physics once the layout has settled
  direction: 'UD' | 'DU' | 'LR' | 'RL'
  sortMethod: 'hubsize' | 'directed'
  shape: 'auto' | 'dot' | 'ellipse' | 'circle' | 'box' | 'diamond' | 'star' | 'triangle' | 'triangleDown' | 'square' | 'hexagon' | 'database' | 'text'
  nodeSize: number              // base radius
  sizeBy: 'fixed' | 'degree'
  labels: boolean
  /** Names under the nodes, or inside them (as on the X2K page); shapes that hold their name (box, ellipse…) always have it inside. */
  labelPlace: 'below' | 'inside'
  labelSize: number
  labelOutline: boolean
  labelBold: boolean
  /** Move nodes so that no name covers another node or name. */
  spread: boolean
  curve: EdgeCurve
  edgeWidth: 'auto' | 'weight' | 'fixed'
  edgeOpacity: number           // 0.1–1
  dashes: boolean
  bundling: number              // 0 (off) – 1: force-directed edge bundling strength
  shadows: boolean
  navigation: boolean
  dragNodes: boolean
  hideEdgesOnDrag: boolean
}

export const ENGINES: { value: NetworkEngine; label: string; hint: string }[] = [
  { value: 'barnesHut', label: 'Force-directed (Barnes–Hut)', hint: 'Live physics; fast general-purpose layout' },
  { value: 'forceAtlas2Based', label: 'Force Atlas 2', hint: 'Live physics; separates communities well' },
  { value: 'repulsion', label: 'Repulsion', hint: 'Live physics; evenly spread nodes' },
  { value: 'hierarchicalRepulsion', label: 'Hierarchical repulsion', hint: 'Live physics tuned for layered graphs' },
  { value: 'hierarchical', label: 'Hierarchical (layered)', hint: 'Nodes in levels, hubs first; choose the direction' },
]

export const SHAPES: { value: NetworkStyle['shape']; label: string }[] = [
  { value: 'auto', label: 'By type (default)' }, { value: 'dot', label: 'Dot' }, { value: 'ellipse', label: 'Ellipse (label inside)' },
  { value: 'box', label: 'Box (label inside)' }, { value: 'circle', label: 'Circle (label inside)' }, { value: 'diamond', label: 'Diamond' },
  { value: 'square', label: 'Square' }, { value: 'hexagon', label: 'Hexagon' }, { value: 'star', label: 'Star' },
  { value: 'triangle', label: 'Triangle' }, { value: 'triangleDown', label: 'Triangle down' }, { value: 'database', label: 'Database' },
  { value: 'text', label: 'Text only' },
]

export const CURVES: { value: EdgeCurve; label: string }[] = [
  { value: 'straight', label: 'Straight' }, { value: 'dynamic', label: 'Dynamic' }, { value: 'continuous', label: 'Continuous' },
  { value: 'discrete', label: 'Discrete' }, { value: 'curvedCW', label: 'Curved (clockwise)' }, { value: 'curvedCCW', label: 'Curved (anticlockwise)' },
  { value: 'cubicBezier', label: 'Cubic Bézier' }, { value: 'diagonalCross', label: 'Diagonal cross' }, { value: 'straightCross', label: 'Straight cross' },
  { value: 'horizontal', label: 'Horizontal' }, { value: 'vertical', label: 'Vertical' },
]

export const DEFAULT_STYLE: NetworkStyle = {
  engine: 'precomputed', spacing: 1, freeze: true, direction: 'UD', sortMethod: 'hubsize',
  shape: 'auto', nodeSize: 14, sizeBy: 'fixed', labels: true, labelPlace: 'below', labelSize: 14, labelOutline: true, labelBold: false, spread: false,
  curve: 'straight', edgeWidth: 'auto', edgeOpacity: 0.8, dashes: false, bundling: 0, shadows: false,
  navigation: true, dragNodes: true, hideEdgesOnDrag: false,
}

const KEY = 'flame-network-style'

function load(scope: string, defaults: NetworkStyle): NetworkStyle {
  try {
    const raw = sessionStorage.getItem(`${KEY}:${scope}`)
    return raw ? { ...defaults, ...JSON.parse(raw) } : defaults
  } catch {
    return defaults
  }
}

/** Style state for one kind of network ("results", "ppi"), remembered for the session. */
export function useNetworkStyle(scope: string, overrides: Partial<NetworkStyle> = {}) {
  const defaults = { ...DEFAULT_STYLE, ...overrides }
  const [style, setStyleState] = useState<NetworkStyle>(() => load(scope, defaults))
  const setStyle = (s: NetworkStyle) => {
    setStyleState(s)
    try { sessionStorage.setItem(`${KEY}:${scope}`, JSON.stringify(s)) } catch { /* storage unavailable */ }
  }
  return { style, setStyle, reset: () => setStyle(defaults), defaults }
}

/** Edges are bundled (and drawn by Flame, not vis-network) when the slider is on and the network is small enough. */
export const bundlingOn = (s: NetworkStyle, edgeCount: number, max: number) => s.bundling > 0 && edgeCount > 0 && edgeCount <= max

/**
 * vis-network options for a style. `fg`/`bg` are the theme's text and surface colours. With
 * `bundled`, vis-network's own edges are invisible (still there for hover and selection) and
 * straight; the bundled curves are drawn underneath.
 */
export function visOptions(s: NetworkStyle, fg: string, bg: string, bundled = false): Options {
  const physics = s.engine !== 'precomputed' && s.engine !== 'hierarchical'
  const k = s.spacing
  const solvers = {
    barnesHut: { gravitationalConstant: -3000 * k, springLength: 120 * k, springConstant: 0.03, avoidOverlap: 0.2 },
    forceAtlas2Based: { gravitationalConstant: -60 * k, springLength: 100 * k, springConstant: 0.08, avoidOverlap: 0.3 },
    repulsion: { nodeDistance: 140 * k, springLength: 160 * k, centralGravity: 0.2 },
    hierarchicalRepulsion: { nodeDistance: 140 * k, springLength: 120 * k, avoidOverlap: 0.5 },
  }
  return {
    autoResize: true,
    physics: physics
      ? { enabled: true, solver: s.engine, [s.engine]: solvers[s.engine as keyof typeof solvers], stabilization: { enabled: true, iterations: 300, fit: true } }
      : { enabled: false },
    layout: {
      // The same start every time, so a network looks the same whenever it is opened.
      randomSeed: 7,
      improvedLayout: physics,
      hierarchical: s.engine === 'hierarchical'
        ? { enabled: true, direction: s.direction, sortMethod: s.sortMethod, levelSeparation: 150 * k, nodeSpacing: 120 * k, treeSpacing: 200 * k, shakeTowards: 'roots' }
        : { enabled: false },
    },
    interaction: {
      hover: true, multiselect: true, navigationButtons: s.navigation, keyboard: { enabled: s.navigation, bindToWindow: false },
      dragNodes: s.dragNodes, hideEdgesOnDrag: s.hideEdgesOnDrag, tooltipDelay: 150,
    },
    nodes: {
      borderWidth: 1, size: s.nodeSize, shadow: s.shadows,
      scaling: { min: s.nodeSize * 0.6, max: s.nodeSize * 2.6, label: { enabled: false } },
      font: { color: fg, size: s.labelSize, multi: s.labelBold ? 'html' : false, face: getChartText().family.replace(/"/g, '') || 'Inter, system-ui, sans-serif', strokeWidth: s.labelOutline ? 3 : 0, strokeColor: bg },
    },
    edges: {
      color: { color: '#9ca3af', highlight: '#f97316', hover: '#8b5cf6', opacity: bundled ? 0 : s.edgeOpacity },
      smooth: bundled || s.curve === 'straight' ? false : { enabled: true, type: s.curve, roundness: 0.4 },
      dashes: s.dashes, shadow: s.shadows, selectionWidth: 2, hoverWidth: 1.5,
      scaling: { min: 1, max: 8, label: { enabled: false } },
    },
  }
}

/**
 * Shifts (dx, dy) that take overlapping boxes (centre x, y and size w, h) apart, each pair along the
 * direction where it overlaps least. Boxes that overlap nothing stay where they are.
 */
export function separateBoxes(boxes: { x: number; y: number; w: number; h: number }[], rounds = 400): [number, number][] {
  const p = boxes.map((b) => ({ ...b }))
  for (let r = 0; r < rounds; r++) {
    let moved = false
    for (let i = 0; i < p.length; i++) for (let j = i + 1; j < p.length; j++) {
      const a = p[i], b = p[j]
      const ox = (a.w + b.w) / 2 - Math.abs(a.x - b.x), oy = (a.h + b.h) / 2 - Math.abs(a.y - b.y)
      if (ox <= 0.5 || oy <= 0.5) continue
      moved = true
      if (ox < oy) { const d = (a.x <= b.x ? 1 : -1) * ox * 0.5; a.x -= d; b.x += d }
      else { const d = (a.y < b.y || (a.y === b.y && i < j) ? 1 : -1) * oy * 0.5; a.y -= d; b.y += d }
    }
    if (!moved) break
  }
  return p.map((q, i) => [q.x - boxes[i].x, q.y - boxes[i].y])
}
