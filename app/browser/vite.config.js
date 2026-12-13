// Build settings. base './' makes the built site work from any path: the
// GitHub Pages project site (/TEPS_master/) or a local folder.
import { svelte } from '@sveltejs/vite-plugin-svelte'
import { defineConfig } from 'vite'

// transformers.js points at a second, 27 MB "asyncify" build of the ONNX
// runtime that this app never loads (the meaning worker names the plain wasm
// itself). Leaving it out keeps dist/ small; GitHub Pages sites are limited
// in size.
const dropUnusedWasm = () => ({
  name: 'drop-unused-asyncify-wasm',
  generateBundle(_options, bundle) {
    for (const name of Object.keys(bundle)) if (/asyncify.*\.wasm$/.test(name)) delete bundle[name]
  },
})

export default defineConfig({
  base: './',
  plugins: [svelte(), dropUnusedWasm()],
  worker: { format: 'es', plugins: () => [dropUnusedWasm()] }, // the search worker (#44) is an ES module
  test: { include: ['src/**/*.test.js', 'scripts/**/*.test.js'] },
})
