<!-- Term lists (chainlink #55), a mode of the Trends lens: a heatmap with one
     row per term of a list and one column per year (or institution). A cell is
     the share of the theses under the current filters (view.universe) whose
     title, keywords or abstracts match the term, a search expression in the
     syntax of the search box. All terms are run in the search worker in one
     message (findMany). The maths is in data/termlists.js (tested). Hand-made
     HTML table: colours from the tokens in app.css (--cell-match over --bg,
     at most --cell-max so that --fg stays readable), small denominators hatched,
     the last year dashed, a coverage row under the year columns. A cell opens
     the List with the term as the search and the year or institution as a
     filter. The loaded list is in localStorage; the URL has only `terms=` and
     `termsby=`. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data, ensureCoverage } from '../data/data.svelte.js'
  import { app, view, openList } from '../data/state.svelte.js'
  import { engine, findMany } from '../search/client.svelte.js'
  import { SMALL_N, yearList, coverageByYear } from '../data/stats.js'
  import { parseYears } from '../data/filters.js'
  import { BUNDLED, OWN, parseTermList, groupTerms, institutionColumns, termMatrix, shadeTop, matrixCsv, loadStored, saveStored } from '../data/termlists.js'
  import { saveFile } from '../download/save.js'

  $effect(() => {
    if (data.meta) ensureCoverage()
  })

  const meta = $derived(data.meta)
  const lastYear = $derived(meta?.last_year_incomplete ? meta.years[1] : null)
  const by = $derived(app.termsBy)

  // ---------- the list: bundled, or the visitor's own ----------
  let list = $state.raw(null) // { name, terms, categories }
  let error = $state('')
  let storedNote = $state('')
  let stored = $state.raw(loadStored()) // { name, text } or null
  let showPaste = $state(false)
  let pasteText = $state('')

  /** The yaml parser is a separate chunk, fetched when a list is read. */
  async function readText(text, name) {
    const yaml = await import('yaml')
    return parseTermList(text, name, yaml)
  }

  let loadToken = 0
  $effect(() => {
    const id = app.terms
    const my = ++loadToken
    error = ''
    if (!id) return
    ;(async () => {
      try {
        let l
        if (id === OWN) {
          const s = loadStored()
          if (!s) throw new Error(t('tl.noList'))
          l = await readText(s.text, s.name)
        } else {
          const b = BUNDLED.find((x) => x.id === id)
          const res = await fetch(`${import.meta.env.BASE_URL}termlists/${b.file}`)
          if (!res.ok) throw new Error(`${b.file}: ${res.status}`)
          l = await readText(await res.text(), b.label)
        }
        if (my === loadToken) list = l
      } catch (e) {
        if (my !== loadToken) return
        list = null
        error = t('tl.error', { message: e.message })
      }
    })()
  })

  /** Use YAML text the visitor gave (file or paste): parse it first, so that a
   *  mistake is shown and the list in use is kept. */
  async function useText(text, name) {
    try {
      const l = await readText(text, name)
      storedNote = saveStored(l.name, text) ? t('tl.stored') : t('tl.noStore')
      stored = { name: l.name, text }
      if (app.terms === OWN) list = l // the effect would not run again
      app.terms = OWN
      error = ''
      showPaste = false
    } catch (e) {
      error = t('tl.error', { message: e.message })
    }
  }
  async function onFile(e) {
    const f = e.currentTarget.files?.[0]
    e.currentTarget.value = ''
    if (f) await useText(await f.text(), f.name.replace(/\.[^.]+$/, ''))
  }
  const choose = (e) => (app.terms = e.currentTarget.value)

  // ---------- run the terms in the worker ----------
  let hits = $state.raw(null) // per term the positions that match; null until run
  let runInfo = $state('')
  let runToken = 0
  $effect(() => {
    const l = list
    const phase = engine.phase
    const my = ++runToken
    hits = null
    runInfo = ''
    if (!l || phase !== 'full') return
    const t0 = performance.now()
    findMany(l.terms.map((x) => x.query)).then((r) => {
      if (my !== runToken || !r) return
      hits = r.hits
      runInfo = t('tl.done', { n: l.terms.filter((x) => x.query).length, m: num(data.theses.length), ms: Math.round(performance.now() - t0) })
      console.debug(runInfo)
    })
  })

  // ---------- the matrix ----------
  const universe = $derived(view.universe)
  const yearRange = $derived(parseYears(app.selection.filters.y))
  const columns = $derived.by(() => {
    if (!meta) return []
    if (by === 'inst') return institutionColumns(universe, meta.institutions)
    const [a, b] = meta.years
    const from = Math.max(a, yearRange?.[0] ?? a)
    const to = Math.min(b, yearRange?.[1] ?? b)
    return yearList([from, to]).map((y) => ({ key: y, label: String(y) }))
  })
  const groups = $derived(list ? groupTerms(list) : [])
  const termIndex = $derived(new Map((list?.terms ?? []).map((x, i) => [x, i])))
  const matrix = $derived(list && hits ? termMatrix({ universe, hits, columns, by }) : null)
  // the darkest shade: the 95th percentile of all shares
  const top = $derived(matrix ? shadeTop(matrix.rows.flatMap((r) => (r ? r.cells.filter((c) => !c.small).map((c) => c.share) : []))) : 0)

  /** The colour of a cell: --cell-match over --bg, up to --cell-max (set in
   *  app.css so that --fg is readable on every cell). */
  const shade = (c) => (top > 0 ? Math.min(1, c.share / top) : 0)

  // coverage: authors found / DBH graduates, per year, or per institution over the years in the filter
  const cov = $derived.by(() => {
    if (!data.coverage || !meta) return null
    if (by === 'year') {
      const rows = coverageByYear(data.coverage, columns.map((c) => c.key), app.selection.filters.inst)
      return rows
    }
    const [a, b] = meta.years
    const years = yearList([Math.max(a, yearRange?.[0] ?? a), Math.min(b, yearRange?.[1] ?? b)])
    return columns.map((c) => coverageByYear(data.coverage, years, [c.key]).reduce((s, r) => ({ authors: s.authors + r.authors, graduates: s.graduates + r.graduates }), { authors: 0, graduates: 0 }))
  })
  const covShare = (c) => (c && c.graduates ? c.authors / c.graduates : null)

  const pct = (x) => (x == null ? '–' : `${x < 0.1 ? (Math.round(x * 1000) / 10).toLocaleString('nb-NO') : Math.round(x * 100)} %`)
  const isLast = (c) => by === 'year' && c.key === lastYear

  // ---------- click-through: the List with the term as the search ----------
  function openCell(term, c) {
    const filters = { ...$state.snapshot(app.selection.filters) }
    if (c) filters[by === 'year' ? 'y' : 'inst'] = by === 'year' ? [`${c.key}-${c.key}`] : [c.key]
    openList({ q: term.query, filters })
  }

  let plain = $state(false)
  function downloadCsv() {
    const csv = matrixCsv({ listName: list.name, groups, columns, by, matrix, termIndex })
    saveFile(`begrepsliste_${by === 'year' ? 'aar' : 'institusjon'}.csv`, csv, 'text/csv;charset=utf-8')
  }
  // the text shown in a cell; it also starts the button's accessible name
  // (WCAG 2.5.3: the name must contain the visible text)
  const visible = (cell) => (plain ? `${num(cell.n)} / ${num(cell.d)}` : pct(cell.share))
  const cellLabel = (term, c, cell) =>
    cell.d ? t('tl.cell', { term: term.label, col: c.label, n: num(cell.n), d: num(cell.d), pct: pct(cell.share) }) : t('tl.cellEmpty', { term: term.label, col: c.label })
</script>

<p class="def">{t('tl.intro')}</p>

<div class="trend-controls tl-controls">
  <label class="tl-pick">
    <span class="note">{t('tl.list')}</span>
    <select value={app.terms} onchange={choose}>
      {#each BUNDLED as b (b.id)}<option value={b.id}>{b.label}</option>{/each}
      {#if stored}<option value={OWN}>{t('tl.own', { name: stored.name })}</option>{/if}
    </select>
  </label>
  <label class="toggle tl-file">
    {t('tl.open')}
    <input type="file" accept=".yml,.yaml,.txt,text/yaml" onchange={onFile} class="sr-only" />
  </label>
  <button type="button" class="toggle" aria-expanded={showPaste} onclick={() => (showPaste = !showPaste)}>{t('tl.paste')}</button>
  <div role="group" aria-label={t('tl.columns')} class="seg">
    <span class="note">{t('tl.columns')}</span>
    <button aria-pressed={by === 'year'} onclick={() => (app.termsBy = 'year')}>{t('tl.by.year')}</button>
    <button aria-pressed={by === 'inst'} onclick={() => (app.termsBy = 'inst')}>{t('tl.by.inst')}</button>
  </div>
</div>

{#if showPaste}
  <div class="tl-paste">
    <label>
      {t('tl.pasteLabel')}
      <textarea rows="8" bind:value={pasteText} spellcheck="false" placeholder={'name: Min liste\nterms:\n  - id: mobbing\n    label: Mobbing\n    query: mobbing OR krenkelser'}></textarea>
    </label>
    <p class="note">{t('tl.pasteHelp')}</p>
    <button type="button" class="toggle" disabled={!pasteText.trim()} onclick={() => useText(pasteText, 'Limt liste')}>{t('tl.use')}</button>
    <button type="button" class="toggle" onclick={() => (showPaste = false)}>{t('tl.close')}</button>
  </div>
{/if}
{#if storedNote}<p class="note" role="status">{storedNote}</p>{/if}
{#if error}<p class="tl-error" role="alert">{error}</p>{/if}

{#if !app.terms}
  <p class="hint">{t('tl.noList')}</p>
{:else if !list && !error}
  <p class="loading">{t('tl.loading')}</p>
{:else if list && !universe.length}
  <p class="hint">{t('tl.empty')}</p>
{:else if list && !matrix}
  <p class="loading">{t('tl.waitIndex')}</p>
{:else if list && matrix}
  <p class="note" role="status">{runInfo}</p>
  <p class="dl-row">
    <button type="button" class="toggle" onclick={downloadCsv}>{t('tl.csv')}</button>
    <button type="button" class="toggle" aria-pressed={plain} onclick={() => (plain = !plain)}>{plain ? t('tl.plainHide') : t('tl.plain')}</button>
  </p>
  <p class="note scroll-hint">{t('scroll.hint')}</p>
  <div class="scroll tl-scroll" tabindex="0" role="region" aria-label={t('tl.chart', { by: by === 'year' ? t('tl.by.yearWord') : t('tl.by.instWord') })}>
    <table class="heat" class:plain>
      <caption class="sr-only">{t('tl.chart', { by: by === 'year' ? t('tl.by.yearWord') : t('tl.by.instWord') })}. {list.name}</caption>
      <thead>
        <tr>
          <th scope="col" class="tl-term">{t('tl.term')}</th>
          {#each columns as c (c.key)}
            <th scope="col" class="num" title={c.title}>{c.label}{#if isLast(c)}<small class="tl-incomplete">{t('trend.incompleteTag')}</small>{/if}</th>
          {/each}
          <th scope="col" class="num tl-all">{t('tl.all')}</th>
        </tr>
        <tr class="tl-n">
          <th scope="row" class="tl-term">{t('tl.denominators')}</th>
          {#each columns as c, i (c.key)}<td class="num">{num(matrix.denominators[i])}</td>{/each}
          <td class="num">{num(matrix.total)}</td>
        </tr>
      </thead>
      {#each groups as g (g.key)}
        <tbody>
          {#if g.label}<tr class="tl-group"><th scope="rowgroup" colspan={columns.length + 2}>{g.label}</th></tr>{/if}
          {#each g.terms as term (term.id)}
            {@const m = matrix.rows[termIndex.get(term)]}
            <tr>
              <th scope="row" class="tl-term">
                {#if m}
                  <button class="linkish tl-label" title="{t('tl.rowClick')}: {term.query}" onclick={() => openCell(term, null)}>{term.label}</button>
                {:else}
                  <span title={t('tl.noQuery')}>{term.label}</span> <small class="note">({t('tl.noQuery')})</small>
                {/if}
              </th>
              {#if m}
                {#each columns as c, i (c.key)}
                  {@const cell = m.cells[i]}
                  <td class="num" class:small={cell.small} class:last={isLast(c)} style={!cell.small && cell.share ? `--f:${shade(cell)}` : null} class:tinted={!cell.small && cell.share}>
                    {#if cell.d}
                      <button class="cellbtn" aria-label="{visible(cell)}: {cellLabel(term, c, cell)}. {cell.small ? t('tl.small', { limit: SMALL_N }) : ''} {isLast(c) ? t('tl.incomplete', { year: c.label }) : ''} {t('tl.click')}" title="{cellLabel(term, c, cell)}{cell.small ? '. ' + t('tl.small', { limit: SMALL_N }) : ''}" onclick={() => openCell(term, c)}>
                        {#if plain}{num(cell.n)}<small> / {num(cell.d)}</small>{:else}{pct(cell.share)}{/if}
                      </button>
                    {:else}<span title={cellLabel(term, c, cell)}>–</span>{/if}
                  </td>
                {/each}
                <td class="num tl-all" title={cellLabel(term, { label: t('tl.all') }, m.all)}>{plain ? `${num(m.all.n)} / ${num(m.all.d)}` : pct(m.all.share)}</td>
              {:else}
                <td class="num" colspan={columns.length + 1}>–</td>
              {/if}
            </tr>
          {/each}
        </tbody>
      {/each}
      <tfoot>
        <tr class="tl-cov">
          <th scope="row" class="tl-term">{t('tl.cov')}</th>
          {#each columns as c, i (c.key)}
            <td class="num" title={cov?.[i] ? t('trend.cov.year', { a: num(cov[i].authors), g: num(cov[i].graduates) }) : undefined}>{cov ? pct(covShare(cov[i])) : ''}</td>
          {/each}
          <td></td>
        </tr>
      </tfoot>
    </table>
  </div>
  <p class="note">{t('tl.legend', { limit: SMALL_N })}</p>
  <p class="note">{t('tl.covNote')}</p>
  {#if lastYear && by === 'year' && columns.some((c) => c.key === lastYear)}<p class="note">{t('tl.incomplete', { year: lastYear })}</p>{/if}
{/if}
