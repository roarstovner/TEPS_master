// The meaning-search worker (chainlink #53). It holds the embedding model,
// separate from the keyword-search worker, so that a heavy model never
// blocks typing in the other search. transformers.js is imported only here,
// and only when the visitor has turned meaning search on, so it is not in
// the first page load.
//
// Messages in:   { type: 'load' }                  download (first time) and start the model
//                { type: 'embed', id, text }       turn a text into a vector
// Messages out:  { type: 'progress', file, loaded, total }   while downloading
//                { type: 'ready', ms }                       the model is running
//                { type: 'vector', id, vector, ms }          a Float32Array of 384 numbers
//                { type: 'error', id?, message }
//
// The model (Xenova/multilingual-e5-small, 8-bit) comes from Hugging Face and
// is kept by the browser's Cache API afterwards. The ONNX runtime's wasm
// file is served from this site (not from a CDN): the ?url imports below
// make Vite copy the two files into the build.
import wasmUrl from '../../node_modules/onnxruntime-web/dist/ort-wasm-simd-threaded.wasm?url'
import mjsUrl from '../../node_modules/onnxruntime-web/dist/ort-wasm-simd-threaded.mjs?url'

const MODEL = 'Xenova/multilingual-e5-small'
const PREFIX_QUERY = 'query: ' // what e5 models want in front of a search text
let extractor = null

async function load() {
  const t0 = performance.now()
  const { pipeline, env } = await import('@huggingface/transformers')
  env.allowLocalModels = false
  env.backends.onnx.wasm.wasmPaths = { mjs: new URL(mjsUrl, self.location.href).href, wasm: new URL(wasmUrl, self.location.href).href }
  env.backends.onnx.wasm.numThreads = 1 // several threads need a special page header GitHub Pages cannot send
  extractor = await pipeline('feature-extraction', MODEL, {
    dtype: 'q8',
    progress_callback: (p) => {
      if (p.status === 'progress') postMessage({ type: 'progress', file: p.file, loaded: p.loaded, total: p.total })
    },
  })
  postMessage({ type: 'ready', ms: performance.now() - t0 })
}

onmessage = async (e) => {
  const m = e.data
  try {
    if (m.type === 'load') await load()
    else if (m.type === 'embed') {
      if (!extractor) throw new Error('the model is not loaded')
      const t0 = performance.now()
      const out = await extractor(PREFIX_QUERY + m.text, { pooling: 'mean', normalize: true, truncation: true, max_length: 512 })
      postMessage({ type: 'vector', id: m.id, vector: Float32Array.from(out.data), ms: performance.now() - t0 })
    }
  } catch (err) {
    postMessage({ type: 'error', id: m.id, message: String(err?.message ?? err) })
  }
}
