// The search on the real data (public/data/*.parquet): builds the full
// index as the worker does, and times typical queries. Reports the build
// time, the index size and the query times on the console; fails if a
// query takes 100 ms or more (the design asks for under 100 ms per
// keystroke; the aim is under 20 ms).
import { describe, it, expect } from 'vitest'
import { readFileSync } from 'node:fs'
import { parquetReadObjects } from 'hyparquet'
import { compressors } from 'hyparquet-compressors'
import { buildIndex } from './index.js'
import { parseQuery } from './query.js'
import { runQuery } from './rank.js'
import { makeMarker, snippet } from './snippet.js'

const DATA = new URL('../../public/data/', import.meta.url)
const QUERIES = ['lesing', 'matematikk', '"tilpasset opplæring"', 'KI', 'kunstig intelligens', 'mobbing', 'uteskole', 'motivasjon OR mestring', 'digital*', 'skole']

async function readParquet(name) {
  const buf = readFileSync(new URL(name, DATA))
  return parquetReadObjects({ file: buf.buffer.slice(buf.byteOffset, buf.byteOffset + buf.byteLength), compressors })
}

describe('search on the real data', () => {
  it('builds the index and answers typical queries in under 100 ms', async () => {
    const theses = await readParquet('theses.parquet')
    const texts = new Map((await readParquet('texts.parquet')).map((r) => [r.id, r]))
    // the same fields the worker gets (client.svelte.js)
    const docs = theses.map((r) => ({
      year: Number(r.year),
      title: r.title,
      title_alt: r.title_alt,
      keywords: r.keywords ? String(r.keywords).split('||') : [],
      abstract: texts.get(r.id)?.abstract,
      abstract_alt: texts.get(r.id)?.abstract_alt,
    }))

    const index = buildIndex(docs)
    console.log('index:', index.stats)
    expect(index.stats.theses).toBe(theses.length)

    const lines = []
    for (const q of QUERIES) {
      const parsed = parseQuery(q)
      const first = runQuery(index, parsed) // the first time: word forms looked up
      const again = runQuery(index, parsed) // a keystroke later: forms cached
      const forms = first.terms.map((t) => `${t.text}: ${t.groups.map((g) => `${g.kind} ${g.forms.length}`).join(', ')}`).join('; ')
      lines.push(`${q.padEnd(24)} ${String(first.hits.length).padStart(5)} hits  ${first.ms.toFixed(1).padStart(5)} ms (again ${again.ms.toFixed(1)} ms)  ${forms}`)
      expect(first.ms).toBeLessThan(100)
      expect(first.hits.length).toBeGreaterThan(0)

      // snippets for the first page of hits: cheap enough for the main thread
      const marker = makeMarker(first.terms)
      const t0 = performance.now()
      for (const d of first.hits.slice(0, 50)) {
        const tx = texts.get(theses[d].id)
        if (tx) snippet(tx.abstract, tx.abstract_alt, marker)
      }
      expect(performance.now() - t0).toBeLessThan(100)
    }
    console.log(lines.join('\n'))
  }, 60_000)
})
