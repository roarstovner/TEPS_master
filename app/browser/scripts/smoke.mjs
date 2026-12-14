// Smoke test of the built site in a real browser (chainlink #57). Run it with
// `npm run smoke`. It is not CI: it needs a Chromium on this machine.
//
//   1. uses dist/ (builds it first if it is missing, or with --build);
//   2. starts a preview server on a free port;
//   3. finds a Chromium (see findChrome) and starts it headless with its own
//      temporary profile, driven over the DevTools protocol;
//   4. walks the main flows and checks key texts and that nothing logs an
//      error: Front, search "lesing", untick a word form, filter on an
//      institution, open a thesis and Esc back, Trends split by programme
//      (the search and the filters still shown beside it), Map cluster, the
//      header's Søk back to the last view, Compare preset, Sjekk søket tag, About, Hjelp, the
//      switch between the light and the dark theme (kept over a reload), and an
//      export (CSV ZIP, its file list is checked);
//   5. runs axe-core on every lens in the light and the dark theme and fails
//      on serious or critical violations (--axe-all lists the minor ones too);
//   6. stops the preview server and Chromium and removes the temporary files.
//
// Exit code 0 = all green, 1 = something failed.
import { spawn, spawnSync, execFileSync } from 'node:child_process'
import fs from 'node:fs'
import os from 'node:os'
import path from 'node:path'
import { fileURLToPath } from 'node:url'
import { preview } from 'vite'
import { unzipSync } from 'fflate'

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..')
const args = new Set(process.argv.slice(2))
const failures = []
const check = (ok, what) => {
  console.log(`${ok ? '  ok  ' : ' FAIL '} ${what}`)
  if (!ok) failures.push(what)
}

/** Where a Chromium is looked for: $CHROME, then these names on the PATH,
 *  then the usual macOS and Windows places. */
function findChrome() {
  if (process.env.CHROME) return process.env.CHROME
  const names = ['chromium', 'chromium-browser', 'google-chrome', 'google-chrome-stable', 'chrome', 'microsoft-edge']
  for (const n of names) {
    const r = spawnSync(process.platform === 'win32' ? 'where' : 'which', [n], { encoding: 'utf8' })
    if (r.status === 0) return r.stdout.split('\n')[0].trim()
  }
  const places = [
    '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
    '/Applications/Chromium.app/Contents/MacOS/Chromium',
    'C:\\Program Files\\Google\\Chrome\\Application\\chrome.exe',
  ]
  const hit = places.find((p) => fs.existsSync(p))
  if (hit) return hit
  throw new Error('No Chromium found. Install one or set CHROME=/path/to/chromium.')
}

const sleep = (ms) => new Promise((r) => setTimeout(r, ms))
let server, chrome, profile, downloads

async function cleanup() {
  try { await server?.close() } catch {}
  if (chrome && chrome.exitCode === null) {
    const gone = new Promise((r) => chrome.once('exit', r))
    chrome.kill()
    await Promise.race([gone, sleep(5000)]) // let it release the profile before it is removed
    await sleep(700) // its helper processes close their files a moment later
  }
  for (const d of [profile, downloads]) if (d) fs.rmSync(d, { recursive: true, force: true, maxRetries: 5, retryDelay: 200 })
}

// ---------- the browser, over the DevTools protocol ----------
async function startBrowser() {
  profile = fs.mkdtempSync(path.join(os.tmpdir(), 'teps-smoke-profile-'))
  downloads = fs.mkdtempSync(path.join(os.tmpdir(), 'teps-smoke-dl-'))
  chrome = spawn(findChrome(), ['--headless=new', '--no-sandbox', '--disable-gpu', '--remote-debugging-port=0', `--user-data-dir=${profile}`, 'about:blank'], { stdio: 'ignore' })
  const portFile = path.join(profile, 'DevToolsActivePort')
  for (let i = 0; i < 100 && !fs.existsSync(portFile); i++) await sleep(100)
  if (!fs.existsSync(portFile)) throw new Error('Chromium did not start')
  const port = fs.readFileSync(portFile, 'utf8').split('\n')[0]
  const tgt = await (await fetch(`http://127.0.0.1:${port}/json/new?about:blank`, { method: 'PUT' })).json()
  const ws = new WebSocket(tgt.webSocketDebuggerUrl)
  await new Promise((r) => (ws.onopen = r))
  let n = 0
  const pending = new Map()
  const errors = []
  ws.onmessage = (m) => {
    const d = JSON.parse(m.data)
    if (d.id) { pending.get(d.id)?.(d.result ?? d.error); pending.delete(d.id) }
    else if (d.method === 'Runtime.exceptionThrown') errors.push(d.params.exceptionDetails.exception?.description ?? d.params.exceptionDetails.text)
    else if (d.method === 'Runtime.consoleAPICalled' && d.params.type === 'error') errors.push('console.error: ' + d.params.args.map((a) => a.value ?? a.description).join(' '))
    else if (d.method === 'Log.entryAdded' && d.params.entry.level === 'error') errors.push('log: ' + d.params.entry.text + ' ' + (d.params.entry.url ?? ''))
  }
  const send = (method, params = {}) => new Promise((r) => { const id = ++n; pending.set(id, r); ws.send(JSON.stringify({ id, method, params })) })
  const ev = async (expr) => {
    const r = await send('Runtime.evaluate', { expression: expr, awaitPromise: true, returnByValue: true })
    if (r.exceptionDetails) throw new Error('page script failed: ' + (r.exceptionDetails.exception?.description ?? r.exceptionDetails.text))
    return r.result?.value
  }
  await send('Page.enable'); await send('Runtime.enable'); await send('Log.enable')
  await send('Browser.setDownloadBehavior', { behavior: 'allow', downloadPath: downloads })
  return { send, ev, errors, close: () => ws.close() }
}

async function main() {
  // 1. the site
  if (args.has('--build') || !fs.existsSync(path.join(root, 'dist/index.html'))) {
    console.log('Building dist/ ...')
    execFileSync('npx', ['vite', 'build'], { cwd: root, stdio: 'inherit' })
  }
  server = await preview({ root, preview: { port: 0, strictPort: false, host: '127.0.0.1' }, logLevel: 'silent' })
  const base = server.resolvedUrls.local[0]
  console.log('Serving dist/ at', base)

  const b = await startBrowser()
  const { ev, send, errors } = b
  const waitFor = async (expr, what, ms = 20000) => {
    const t0 = Date.now()
    while (Date.now() - t0 < ms) { if (await ev(expr)) return true; await sleep(100) }
    check(false, `waited for ${what}`)
    throw new Error('timeout: ' + what)
  }
  const go = async (query = '', width = 1200, height = 900) => {
    await send('Emulation.setDeviceMetricsOverride', { width, height, deviceScaleFactor: 1, mobile: false })
    await send('Page.navigate', { url: base + query })
    await sleep(300)
  }
  const click = (selector, text) => ev(`(() => { const e = [...document.querySelectorAll(${JSON.stringify(selector)})].find((x) => !${JSON.stringify(text ?? '')} || x.textContent.trim().startsWith(${JSON.stringify(text ?? '')})); if (!e) return false; e.click(); return true })()`)
  const text = (selector) => ev(`document.querySelector(${JSON.stringify(selector)})?.textContent ?? ''`)
  const search = () => ev('location.search')
  const key = async (k, vk) => { await send('Input.dispatchKeyEvent', { type: k === 'Enter' ? 'keyDown' : 'rawKeyDown', key: k, code: k, windowsVirtualKeyCode: vk, text: k === 'Enter' ? '\r' : undefined }); await send('Input.dispatchKeyEvent', { type: 'keyUp', key: k, code: k, windowsVirtualKeyCode: vk }); await sleep(200) }
  const nav = (label) => click('.nav a', label) // the header: Forside, Søk, Om dataene, Hjelp
  const tab = (label) => click('.view-tabs a', label) // the views of the selection

  console.log('\nFlows')
  // Front
  await go()
  await waitFor(`document.querySelector('.voice-list li')`, 'the Front page')
  check((await text('.front h2')).includes('Hva skriver'), 'Front: heading')
  check((await text('.front')).includes('Om dataene') && /\d.*oppgaver/.test(await text('.front')), 'Front: sentence about the data')
  check(await ev(`document.fonts.ready.then(() => [...document.fonts].some((f) => f.family.includes('Lexend') && f.status === 'loaded'))`), 'Front: the Lexend font is loaded from the site')
  // search "lesing"
  await ev(`document.querySelector('.searchbox input[type=search]').focus()`)
  await send('Input.insertText', { text: 'lesing' })
  await key('Enter', 13)
  await waitFor(`document.querySelector('.thesis-list li')`, 'the list after a search')
  check(/\bav\b.*oppgaver/.test(await text('.ws-count')), 'List: counts line "N av M oppgaver"')
  check((await search()).includes('q=lesing'), 'List: query in the URL')
  // untick a word form
  await waitFor(`document.querySelector('.wordforms input[type=checkbox]')`, 'the word forms')
  await ev(`document.querySelectorAll('.wordforms input[type=checkbox]')[1].click()`)
  await sleep(600)
  await waitFor(`document.querySelector('.wordforms .chip.off')`, 'the unticked form').catch(() => {})
  check((await search()).includes('off='), 'Word forms: unticked form in the URL')
  check(await ev(`document.querySelector('.wordforms .chip.off') !== null`), 'Word forms: the form is shown as unticked')
  // filter institution
  await ev(`[...document.querySelectorAll('.filters fieldset')].find((f) => f.querySelector('legend')?.textContent.startsWith('Institusjon')).querySelector('input').click()`)
  await sleep(500)
  check((await search()).includes('inst='), 'Filter: institution in the URL')
  // open a thesis, Esc back
  await click('.thesis-list .title')
  await waitFor(`document.querySelector('.thesis h2')`, 'the thesis page')
  check((await search()).includes('id='), 'Thesis: id in the URL')
  check((await text('.thesis h2')).length > 3 && (await ev(`document.activeElement?.tagName === 'H2'`)), 'Thesis: title shown and focused')
  await key('Escape', 27)
  await waitFor(`document.querySelector('.thesis-list li')`, 'the list after Esc')
  check(!(await search()).includes('id='), 'Thesis: Esc goes back to the list')
  check(await ev(`document.activeElement?.classList.contains('title')`), 'Thesis: focus is back on the card')
  // Trends split by programme
  await tab('Trender')
  await waitFor(`document.querySelector('.chart svg')`, 'the trend chart')
  check((await text('.view-tabs a[aria-current=page]')) === 'Trender', 'Trends: its tab is the current one')
  check(await ev(`document.querySelector('.searchbox input[type=search]')?.value === 'lesing' && document.querySelector('.filters input:checked') !== null`), 'Trends: the search and the filter are still shown')
  await click('.seg button', 'Program')
  await sleep(500)
  check((await search()).includes('split=prog'), 'Trends: split=prog in the URL')
  check((await ev(`document.querySelectorAll('.legend li').length`)) > 1, 'Trends: one line per programme')
  // Map
  await tab('Kart')
  await waitFor(`document.querySelector('.cluster-list button')`, 'the map clusters', 40000)
  await click('.cluster-list button')
  await sleep(500)
  check((await search()).includes('cluster='), 'Map: cluster in the URL')
  check(await ev(`document.querySelector('.cluster-list button[aria-pressed=true]') !== null`), 'Map: cluster button pressed')
  // the header's Søk goes back to the view seen last
  await nav('Om dataene')
  await waitFor(`document.querySelector('.covtable')`, 'About from the header')
  await nav('Søk')
  await waitFor(`document.querySelector('.cluster-list button')`, 'the Map again')
  check((await search()).includes('lens=map') && (await search()).includes('q=lesing'), 'Header: Søk goes back to the last view, with the selection')
  // Compare preset
  await go('?lens=compare&q=lesing')
  await waitFor(`document.querySelector('.cmp-presets button')`, 'the Compare lens')
  await click('.cmp-presets button')
  await waitFor(`document.querySelector('figure.paired')`, 'Compare results')
  check(true, 'Compare: preset gives paired bars')
  // Sjekk søket
  await go('?lens=screening&q=lesing&seed=123456')
  await waitFor(`document.querySelector('.scr-card')`, 'the Sjekk søket card')
  await ev(`localStorage.clear()`)
  await click('.tagbtn')
  await sleep(300)
  check(await ev(`document.querySelector('.scr-progress .cell:not(.t-none)') !== null`), 'Sjekk søket: a tag is set (the progress list shows it)')
  // About
  await go('?lens=about')
  await waitFor(`document.querySelector('.covtable')`, 'About coverage table')
  check((await ev(`document.querySelectorAll('.covtable tbody tr').length`)) > 3, 'About: coverage table has rows')
  // Hjelp: reachable from the header and from Søketips
  await go('?lens=list&q=lesing')
  await waitFor(`document.querySelector('.search-help')`, 'Søketips')
  await ev(`document.querySelector('.search-help summary').click()`)
  await click('.search-help a', 'Mer hjelp')
  await waitFor(`document.querySelector('.about h3')`, 'the Hjelp page')
  check((await search()).includes('lens=help'), 'Hjelp: opened from Søketips')
  check((await ev(`document.querySelectorAll('main section.about').length`)) >= 10, 'Hjelp: the sections are there')
  await go('')
  await waitFor(`document.querySelector('.voice-list li')`, 'the Front page')
  await nav('Hjelp')
  await waitFor(`document.querySelector('.about h3')`, 'Hjelp from the header')
  check((await text('main h2')).includes('Hjelp'), 'Hjelp: opened from the header')
  // Export: a CSV ZIP
  await go('?lens=list&q=lesing')
  await waitFor(`document.querySelector('.thesis-list li')`, 'the list')
  await waitFor(`!document.querySelector('.dl-button').disabled`, 'the download button')
  await click('.dl-button')
  await sleep(300)
  await click('dialog[open] .dl-actions .primary')
  let zipFile
  for (let i = 0; i < 100 && !zipFile; i++) { await sleep(200); zipFile = fs.readdirSync(downloads).find((f) => f.endsWith('.zip')) }
  check(!!zipFile, 'Export: a ZIP was downloaded')
  if (zipFile) {
    const names = Object.keys(unzipSync(new Uint8Array(fs.readFileSync(path.join(downloads, zipFile))))).sort()
    for (const want of ['masteroppgaver.csv', 'manifest.json', 'variabler.csv', 'ider.csv', 'rebuild.R', 'LESMEG.txt']) check(names.includes(want), `Export: ZIP has ${want}`)
  }
  // Lys | Mørk in the header: the choice is kept over a reload; choosing the
  // system's own theme again forgets it (the system here is light)
  const theme = () => ev('document.documentElement.dataset.theme')
  const saved = () => ev(`localStorage.getItem('teps-theme')`)
  await click('.theme-switch button', 'Mørk')
  check((await theme()) === 'dark' && (await saved()) === 'dark', 'Theme: Mørk makes the page dark and is kept')
  check(await ev(`getComputedStyle(document.body).backgroundColor !== 'rgb(251, 252, 251)'`), 'Theme: the dark colours are used')
  await go('?lens=list&q=lesing')
  await waitFor(`document.querySelector('.thesis-list li')`, 'the list after a reload')
  check((await theme()) === 'dark' && (await ev(`document.querySelector('.theme-switch button[aria-pressed=true]')?.textContent.trim()`)) === 'Mørk', 'Theme: still dark after a reload, Mørk pressed')
  await click('.theme-switch button', 'Lys')
  check((await theme()) === 'light' && (await saved()) === null, 'Theme: Lys goes back to light and follows the system again')
  check(errors.length === 0, `no console errors during the flows${errors.length ? ': ' + errors.slice(0, 3).join(' | ') : ''}`)
  errors.length = 0

  // axe on every lens, both themes
  console.log('\naxe-core (serious and critical fail)')
  const axeSource = fs.readFileSync(path.join(root, 'node_modules/axe-core/axe.min.js'), 'utf8')
  const pages = {
    Front: '', List: '?lens=list&q=lesing', Trends: '?lens=trends&q=lesing&split=prog', Begrepslister: '?lens=trends&terms=lk20',
    Map: '?lens=map', Compare: '?lens=compare&q=lesing', SjekkSoket: '?lens=screening&q=lesing&seed=123456', About: '?lens=about', Hjelp: '?lens=help',
  }
  const ready = { Front: '.voice-list li', List: '.thesis-list li', Trends: '.chart svg', Begrepslister: 'table.heat td', Map: '.cluster-list button', Compare: 'figure.paired', SjekkSoket: '.scr-card', About: '.covtable', Hjelp: '.about h3' }
  for (const [name, query] of Object.entries(pages)) {
    await go(query)
    await waitFor(`document.querySelector(${JSON.stringify(ready[name])})`, name, 40000)
    await sleep(1200)
    for (const theme of ['light', 'dark']) {
      await send('Emulation.setEmulatedMedia', { features: [{ name: 'prefers-color-scheme', value: theme }] })
      await sleep(200)
      await ev(axeSource)
      const found = await ev(`axe.run(document, { runOnly: { type: 'tag', values: ['wcag2a', 'wcag2aa', 'wcag21a', 'wcag21aa'] } }).then((r) => r.violations.map((v) => ({ id: v.id, impact: v.impact, n: v.nodes.length, where: v.nodes[0].target.join(' ') })))`)
      const bad = found.filter((v) => ['serious', 'critical'].includes(v.impact))
      const minor = found.filter((v) => !['serious', 'critical'].includes(v.impact))
      if (args.has('--axe-all')) for (const v of minor) console.log(`        (${v.impact}) ${v.id} x${v.n}: ${v.where}`)
      check(bad.length === 0, `axe ${name}, ${theme}${bad.length ? ': ' + bad.map((v) => `${v.id} (${v.impact}) x${v.n} at ${v.where}`).join('; ') : ''}`)
    }
    await send('Emulation.setEmulatedMedia', { features: [] })
  }
  check(errors.length === 0, `no console errors while auditing${errors.length ? ': ' + errors.slice(0, 3).join(' | ') : ''}`)
  b.close()
}

try {
  await main()
} catch (e) {
  console.error('\nsmoke test stopped:', e.message)
  failures.push(e.message)
}
await cleanup()
console.log(failures.length ? `\n${failures.length} problem(s)` : '\nAll green')
process.exit(failures.length ? 1 : 0)
