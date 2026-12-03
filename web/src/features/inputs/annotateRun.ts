/**
 * Limits of "From text": how big an uploaded file may be, and how long one document may take
 * with the EXTRACT tagger. A long document goes to the tagger in parts; they share one time
 * budget, and when it runs out (or the user presses Stop) Flame stops waiting for this document's
 * requests: the entities from the parts already done are kept, and the rest of Flame (other tabs,
 * other requests) is not affected. Only the browser stops waiting: a tagger job already running on
 * the server is not cancelled (fetch_async's mirai task does not see the client leave). It ends by
 * its own timeout (TEXTMINING_TIMEOUT_MS, the same 2 minutes), which frees its worker.
 */

/** Largest CSV file "From text" opens (Paste text and CSV table; PDFs have their own limit). */
export const TEXT_FILE_MAX_BYTES = 10 * 1024 * 1024
/** Time one document (all its parts) may take with the tagger. */
export const ANNOTATE_LIMIT_MS = 2 * 60 * 1000

export const fileSizeText = (bytes: number) => `${(bytes / 1024 / 1024).toFixed(1)} MB`
/** Why a file is refused, or null when its size is fine (checked before it is read). */
export const tooBig = (f: { name: string; size: number }, max = TEXT_FILE_MAX_BYTES) =>
  f.size > max ? `${f.name} is ${fileSizeText(f.size)}; files can be at most ${Math.round(max / 1024 / 1024)} MB.` : null

export interface PartsResult<E> {
  found: E[]
  /** Parts the tagger answered. */
  done: number
  /** Parts that failed (after one retry), and the last error. */
  failed: number
  error: unknown
  /** Why the run ended early: the time limit, or the user's Stop. */
  stopped: 'time' | 'user' | null
}

const isAbort = (e: unknown) => (e as Error)?.name === 'AbortError'

/**
 * Ask the tagger for each part in turn within `limitMs`. A failed part is tried once more, then
 * skipped (its entities are missing, the others are kept). Entities are merged by `key`.
 */
export async function annotateParts<E>(parts: string[], ask: (text: string, signal: AbortSignal) => Promise<E[]>, key: (e: E) => string,
  opts: { signal?: AbortSignal; limitMs?: number; onPart?: (i: number, n: number) => void } = {}): Promise<PartsResult<E>> {
  const ctrl = new AbortController()
  let stopped: PartsResult<E>['stopped'] = null
  const timer = setTimeout(() => { stopped = 'time'; ctrl.abort() }, opts.limitMs ?? ANNOTATE_LIMIT_MS)
  const onStop = () => { stopped ??= 'user'; ctrl.abort() }
  if (opts.signal?.aborted) onStop(); else opts.signal?.addEventListener('abort', onStop)
  const seen = new Set<string>(), found: E[] = []
  let done = 0, failed = 0, error: unknown = null
  try {
    for (const [i, text] of parts.entries()) {
      if (ctrl.signal.aborted) break
      opts.onPart?.(i, parts.length)
      let got: E[] | null = null
      for (let attempt = 0; attempt < 2 && got === null && !ctrl.signal.aborted; attempt++) {
        try { got = await ask(text, ctrl.signal) }
        catch (e) { if (isAbort(e) || ctrl.signal.aborted) break; error = e }
      }
      if (ctrl.signal.aborted) break
      if (got === null) { failed++; continue }
      done++
      for (const e of got) { const k = key(e); if (!seen.has(k)) { seen.add(k); found.push(e) } }
    }
  } finally {
    clearTimeout(timer)
    opts.signal?.removeEventListener('abort', onStop)
  }
  return { found, done, failed, error, stopped }
}

/** What to tell the user about a run that did not annotate every part (null when it did). */
export function partsNote(r: PartsResult<unknown>, total: number, what: string): string | null {
  const rest = total - r.done
  if (r.stopped === 'time') {
    return `Flame stopped waiting for the tagger after ${ANNOTATE_LIMIT_MS / 60000} minutes${total > 1 ? `: ${r.done} of ${total} parts of this ${what} were annotated` : ''}.` +
      ` ${r.done ? 'The entities found so far are shown; the rest are missing.' : 'No entities were found in time.'} Try a smaller ${what} or fewer entity types, or press Annotate again later.`
  }
  if (r.stopped === 'user') {
    return `You stopped the annotation${total > 1 ? ` after ${r.done} of ${total} parts` : ''}.${r.done ? ' The entities found so far are shown.' : ''} Press Annotate again to start over.`
  }
  if (r.failed && r.done) {
    const why = r.error instanceof Error ? ` (${r.error.message})` : ''
    return `${rest} of ${total} parts of this ${what} could not be annotated${why}; the entities shown come from the other parts. Press Annotate again to retry.`
  }
  return null
}
