// Build settings. base './' makes the built site work from any path: the
// GitHub Pages project site (/TEPS_master/) or a local folder.
import { svelte } from '@sveltejs/vite-plugin-svelte'
import { defineConfig } from 'vite'

export default defineConfig({
  base: './',
  plugins: [svelte()],
  worker: { format: 'es' }, // the search worker (#44) is an ES module
  test: { include: ['src/**/*.test.js', 'scripts/**/*.test.js'] },
})
