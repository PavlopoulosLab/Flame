// Edge bundling off the main thread: the page stays responsive while a large network is bundled.
import { bundleEdges, type BundleInput } from './edgeBundling'

const scope = self as unknown as { onmessage: ((ev: MessageEvent) => void) | null; postMessage: (m: unknown, transfer: Transferable[]) => void }

scope.onmessage = (ev: MessageEvent<{ seq: number; edges: BundleInput[] }>) => {
  const { seq, edges } = ev.data
  const paths = bundleEdges(edges)
  const list = paths ? [...paths.entries()] : null
  scope.postMessage({ seq, paths: list }, list ? list.map(([, p]) => p.buffer as ArrayBuffer) : [])
}
