<!-- Compare lens (chainlink #54): group A (the current selection) against
     group B, and what is typical of each.
       B = "Resten" (theses under the same filters that are not in A),
           "Alle oppgaver", or "Et eget utvalg" with its own search and
           filters (in the URL as b=own, b_q, b_inst ...; data/url.js).
     Shown side by side, always with the number each share is of: theses per
     year, programme, institution (paired bars, in alphabetical order, no
     ranking) and, when the map is loaded, per automatic cluster (the ones
     that differ most). The typical words (search/compare.js, computed in
     the search worker) are listed for each group with their document
     frequencies; a word links to the List. All of it is descriptive. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data, ensureMap } from '../data/data.svelte.js'
  import { app, view, hrefFor, openList, listStateFor } from '../data/state.svelte.js'
  import { engine, findTheses, compareWords } from '../search/client.svelte.js'
  import { LANGUAGES, facetCounts, parseYears, yearsValue, toggleValue, filterTheses } from '../data/filters.js'
  import { yearList } from '../data/stats.js'
  import { ownTheses, groupB, distribution, clusterDifferences, presetProgrammes, presetYears, swapped, activePreset, withWord, lastFullYear } from '../data/compare.js'
  import { B_MODES } from '../data/url.js'
  import PairedBars from '../lib/PairedBars.svelte'
  import CheckList from '../lib/CheckList.svelte'

  const meta = $derived(data.meta)
  const cmp = $derived(app.compare)
  const sel = $derived(app.selection)

  // the cluster shares need the map; it is loaded when this lens opens
  $effect(() => {
    if (data.theses.length) ensureMap()
  })

  // --- group A and group B ---
  const A = $derived(view.hits)

  // B's own search: the worker answers with the positions of the matches
  let ownPositions = $state.raw(null) // null = no search text (every thesis)
  let ownToken = 0
  $effect(() => {
    const q = cmp.q.trim()
    const on = cmp.b === 'own' && q !== '' && engine.phase !== 'none'
    const my = ++ownToken
    if (!on) {
      ownPositions = null
      return
    }
    findTheses(q).then((hits) => {
      if (my === ownToken && hits) ownPositions = hits
    })
  })
  const waitingForOwn = $derived(cmp.b === 'own' && cmp.q.trim() !== '' && ownPositions === null)
  // B's search hits before its filters (for the counts next to its filters)
  const ownBase = $derived(cmp.b === 'own' ? ownTheses(data.theses, cmp.q.trim() ? ownPositions : null, {}) : [])
  const own = $derived(cmp.b === 'own' ? filterTheses(ownBase, cmp.filters) : [])
  const B = $derived(waitingForOwn ? [] : groupB(cmp.b, { hits: A, universe: view.universe, all: data.theses, own }))

  // --- changing B and A ---
  const setB = (patch) => (app.compare = { ...cmp, ...patch })
  const setBFilter = (key, values) => {
    const f = { ...cmp.filters }
    if (values.length) f[key] = values
    else delete f[key]
    setB({ filters: f })
  }
  const toggleB = (key, value) => setB({ filters: toggleValue(cmp.filters, key, value) })
  /** Start B as a copy of A's search and filters (so it can be edited). */
  const chooseB = (b) => setB(b === 'own' && cmp.b !== 'own' && !cmp.q && !Object.keys(cmp.filters).length ? { b, q: sel.q, filters: { ...sel.filters } } : { b })
  function applyPreset(p) {
    app.selection = { ...sel, ...p.selection, off: {} }
    app.compare = p.compare
  }
  const preset = $derived(meta ? activePreset(sel, cmp, meta) : null)
  const swap = $derived(swapped(sel, cmp))
  function doSwap() {
    const s = swap // read first: `swap` is derived from the state that is changed below
    if (!s) return
    app.selection = { ...sel, ...s.selection }
    app.compare = s.compare
  }

  // --- names for the table rows and the descriptions ---
  const instLabel = (code) => meta?.institutions.find((i) => i.code === code)?.label ?? code
  const instName = (code) => meta?.institutions.find((i) => i.code === code)?.name ?? code
  const progLabel = (code) => (code === 'unknown' ? t('programme.unknown') : code)
  /** "søket «lesing», MGLU 1-7, NTNU, 2022" */
  function describe(q, filters) {
    const parts = []
    if (q?.trim()) parts.push(t('cmp.aQuery', { q: q.trim() }))
    for (const [key, values] of Object.entries(filters)) {
      if (!values?.length) continue
      if (key === 'y') {
        const r = parseYears(values)
        if (r) parts.push(r[0] === r[1] ? String(r[0]) : `${r[0] ?? ''}–${r[1] ?? ''}`)
      } else if (key === 'inst') parts.push(values.map(instLabel).join(' / '))
      else if (key === 'prog') parts.push(values.map(progLabel).join(' / '))
      else if (key === 'lang') parts.push(values.map((v) => t(`lang.${v}`)).join(' / '))
      else if (key === 'authors2') parts.push(t('filter.authors2'))
      else if (key === 'abstract') parts.push(t('filter.abstract'))
      else if (key === 'cluster' || key === 'lasso') parts.push(t('filter.chip.lasso'))
      else parts.push(`${key}: ${values.join(', ')}`)
    }
    return parts.length ? parts.join(', ') : q === undefined ? '' : t('cmp.aAll')
  }
  const aText = $derived(describe(sel.q, sel.filters) || t('cmp.aAll'))
  const bText = $derived(cmp.b === 'rest' ? t('cmp.b.restHint') : cmp.b === 'all' ? t('cmp.b.all') : describe(cmp.q, cmp.filters) || t('cmp.aAll'))

  // --- shares: years, programmes, institutions, clusters ---
  const years = $derived(meta ? yearList(meta.years) : [])
  const lastYear = $derived(meta?.last_year_incomplete ? meta.years[1] : null)
  const rows = (keys, keyOf, label, title) => {
    const a = distribution(A, keys, keyOf)
    const b = distribution(B, keys, keyOf)
    return keys.map((key, i) => ({ key, label: label(key), title: title?.(key), a: a[i], b: b[i] }))
  }
  const yearRows = $derived(rows(years, (th) => th.year, (y) => (y === lastYear ? `${y} (${t('cmp.incomplete')})` : String(y))))
  const progRows = $derived(rows((meta?.programmes ?? []).map((p) => p.code), (th) => th.programme, progLabel))
  const instRows = $derived.by(() => {
    const collator = new Intl.Collator('nb')
    const codes = (meta?.institutions ?? []).map((i) => i.code).sort((x, y) => collator.compare(instLabel(x), instLabel(y)))
    return rows(codes, (th) => th.institution, instLabel, instName).filter((r) => r.a.n || r.b.n)
  })
  const CLUSTERS = 8
  const clusterRows = $derived.by(() => {
    if (!data.map) return null
    const diffs = clusterDifferences(A, B, (th) => data.map.cluster[th.row], CLUSTERS)
    return diffs.map((d) => {
      const c = data.map.clusters.find((x) => x.id === d.id)
      return {
        key: d.id,
        label: t('cmp.cluster.label', { id: d.id, words: c ? c.words.slice(0, 3).join(', ') : '' }),
        a: { n: d.a, share: A.length ? d.shareA : null },
        b: { n: d.b, share: B.length ? d.shareB : null },
      }
    })
  })

  // --- typical words, computed in the worker ---
  let words = $state.raw(null)
  let busy = $state(false)
  let token = 0
  $effect(() => {
    const a = A
    const b = B
    const phase = engine.phase
    const my = ++token
    if (phase !== 'full') {
      words = null
      busy = false
      return
    }
    if (!a.length || !b.length) {
      words = { nA: a.length, nB: b.length, a: [], b: [], words: 0, ms: 0 }
      busy = false
      return
    }
    busy = true
    // a short wait so that typing in a search box does not start a count per key
    const timer = setTimeout(async () => {
      const r = await compareWords(a.map((th) => th.row), b.map((th) => th.row))
      if (my !== token) return
      if (r) words = r
      busy = false
    }, 150)
    return () => clearTimeout(timer)
  })

  // A word links to the List: for A, A's search with the word added; for
  // B, B's search (or its filters) with the word added.
  const aWordSel = (word) => (sel.mode === 'meaning' ? { q: word, filters: { ...sel.filters } } : { q: withWord(sel.q, word), filters: { ...sel.filters } })
  const bWordSel = (word) =>
    cmp.b === 'own' ? { q: withWord(cmp.q, word), filters: { ...cmp.filters } } : { q: word, filters: cmp.b === 'rest' ? { ...sel.filters } : {} }
  const wordHref = (side, word) => hrefFor(listStateFor(side === 'a' ? aWordSel(word) : bWordSel(word)))
  function openWord(e, side, word) {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    openList(side === 'a' ? aWordSel(word) : bWordSel(word))
  }
  const pct = (df, n) => `${Math.round((df / n) * 100)} %`
  const ratioText = (r) => t('cmp.words.times', { r: r >= 10 ? Math.round(r) : r.toFixed(1).replace('.', ',') })

  // --- B's year selects ---
  const bRange = $derived(parseYears(cmp.filters.y) ?? [null, null])
  function setBYear(which, value) {
    const v = value ? Number(value) : null
    const [from, to] = bRange
    const next = which === 'from' ? [v, to] : [from, v]
    if (next[0] && next[1] && next[0] > next[1]) next[which === 'from' ? 1 : 0] = v
    setBFilter('y', yearsValue(next[0], next[1]))
  }
  const bFacets = $derived(cmp.b === 'own' ? facetCounts(ownBase, cmp.filters) : null)
  const bOptions = (list, facet, labelOf, titleOf) => list.map((v) => ({ value: v, label: labelOf(v), title: titleOf?.(v), n: bFacets?.[facet].get(v) ?? 0 }))
  const bInst = $derived(bOptions((meta?.institutions ?? []).map((i) => i.code), 'inst', instLabel, instName))
  const bProg = $derived(bOptions((meta?.programmes ?? []).map((p) => p.code), 'prog', progLabel))
  const bLang = $derived(bOptions(LANGUAGES, 'lang', (l) => t(`lang.${l}`)))

  const full = $derived(engine.phase === 'full')
</script>

<h2>{t('cmp.heading')}</h2>
{#if !meta || !data.theses.length}
  <p class="loading">{t('load.theses')}</p>
{:else}
  <p class="hint">{t('cmp.intro')}</p>

  <div class="cmp-presets" role="group" aria-label={t('cmp.preset')}>
    <span class="note">{t('cmp.preset')}</span>
    <button type="button" aria-pressed={preset === 'prog'} onclick={() => applyPreset(presetProgrammes(sel))}>{t('cmp.preset.prog')}</button>
    <button type="button" aria-pressed={preset === 'years'} onclick={() => applyPreset(presetYears(sel, meta))}>
      {t('cmp.preset.years', { a: meta.years[0], b: lastFullYear(meta) })}
    </button>
    <button type="button" onclick={doSwap} disabled={!swap} title={swap ? undefined : t('cmp.swap.off')}>{t('cmp.swap')}</button>
  </div>
  {#if lastYear}<p class="note">{t('cmp.preset.note', { year: lastYear, b: lastFullYear(meta) })}</p>{/if}

  <div class="cmp-groups">
    <section class="cmp-box" aria-labelledby="cmp-a">
      <h3 id="cmp-a"><i class="sw-a"></i>{t('cmp.a')}</h3>
      <p>{aText}</p>
      <p>{num(A.length)} {t('cmp.unit')}. <a href={hrefFor({ ...app, lens: 'list', id: null })} onclick={(e) => { e.preventDefault(); openList({ ...sel }) }}>{t('cmp.aEdit')}</a></p>
    </section>
    <section class="cmp-box" aria-labelledby="cmp-b">
      <h3 id="cmp-b"><i class="sw-b"></i>{t('cmp.b')}</h3>
      <fieldset class="seg">
        <legend class="sr-only">{t('cmp.b')}</legend>
        {#each B_MODES as m (m)}
          <label title={m === 'rest' ? t('cmp.b.restHint') : undefined}>
            <input type="radio" name="cmp-b" value={m} checked={cmp.b === m} onchange={() => chooseB(m)} />{t(`cmp.b.${m}`)}
          </label>
        {/each}
      </fieldset>
      {#if cmp.b === 'own'}
        <label class="note" for="cmp-bq">{t('cmp.bSearch')}</label>
        <input id="cmp-bq" class="cmp-bq" type="search" value={cmp.q} oninput={(e) => setB({ q: e.currentTarget.value })} aria-describedby="cmp-bq-note" />
        <p id="cmp-bq-note" class="note">{t('cmp.bSearchNote')}</p>
        <div class="cmp-edit">
          <fieldset class="checklist">
            <legend>{t('filter.year')}</legend>
            <label>{t('filter.yearFrom')}
              <select value={bRange[0] ?? ''} onchange={(e) => setBYear('from', e.currentTarget.value)}>
                <option value="">{t('filter.yearAny')}</option>
                {#each years as y (y)}<option value={y}>{y}</option>{/each}
              </select>
            </label>
            <label>{t('filter.yearTo')}
              <select value={bRange[1] ?? ''} onchange={(e) => setBYear('to', e.currentTarget.value)}>
                <option value="">{t('filter.yearAny')}</option>
                {#each years as y (y)}<option value={y}>{y}</option>{/each}
              </select>
            </label>
          </fieldset>
          <CheckList legend={t('filter.prog')} options={bProg} selected={cmp.filters.prog} ontoggle={(v) => toggleB('prog', v)} />
          <CheckList legend={t('filter.inst')} options={bInst} selected={cmp.filters.inst} ontoggle={(v) => toggleB('inst', v)} />
          <CheckList legend={t('filter.lang')} options={bLang} selected={cmp.filters.lang} ontoggle={(v) => toggleB('lang', v)} />
        </div>
        <p>{bText}</p>
      {:else}
        <p>{bText}</p>
      {/if}
      <p>{num(B.length)} {t('cmp.unit')}.</p>
    </section>
  </div>

  <p role="status" class="sr-only">{t('cmp.counts', { a: num(A.length), b: num(B.length) })}</p>

  {#if !A.length}
    <p class="hint">{t('cmp.empty.a')}</p>
  {:else if !B.length && !waitingForOwn}
    <p class="hint">{t('cmp.empty.b')}</p>
  {:else}
    <section aria-labelledby="cmp-words">
      <h3 id="cmp-words">{t('cmp.words')}</h3>
      <p class="cmp-explain">{t('cmp.words.explain')}</p>
      {#if !full}
        <p class="note">{t('cmp.words.building')}</p>
      {:else if busy || !words}
        <p class="note" role="status">{t('cmp.words.busy')}</p>
      {:else}
        <div class="cmp-words">
          {#each [['a', words.a, 'cmp.words.a'], ['b', words.b, 'cmp.words.b']] as [side, list, title] (side)}
            <div>
              <table>
                <caption class="sr-only">{t(title)}</caption>
                <thead>
                  <tr>
                    <th scope="col"><i class="sw sw-{side}"></i>{t(title)}</th>
                    <th scope="col" class="num">{t('cmp.A')} <small>({num(words.nA)})</small></th>
                    <th scope="col" class="num">{t('cmp.B')} <small>({num(words.nB)})</small></th>
                    <th scope="col" class="num">{t('cmp.words.ratio')}</th>
                  </tr>
                </thead>
                <tbody>
                  {#each list as w (w.word)}
                    <tr>
                      <th scope="row">
                        <a href={wordHref(side, w.word)} onclick={(e) => openWord(e, side, w.word)} title={t(side === 'a' ? 'cmp.words.link' : 'cmp.words.linkB', { word: w.word })}>{w.word}</a>
                      </th>
                      <td class="num" title={t('cmp.words.cellA', { df: num(w.dfA), n: num(words.nA) })}>{num(w.dfA)} <small>({pct(w.dfA, words.nA)})</small></td>
                      <td class="num" title={t('cmp.words.cellA', { df: num(w.dfB), n: num(words.nB) })}>{num(w.dfB)} <small>({pct(w.dfB, words.nB)})</small></td>
                      <td class="num">{ratioText(w.ratio)}</td>
                    </tr>
                  {:else}
                    <tr><td colspan="4" class="hint">{t('cmp.words.none')}</td></tr>
                  {/each}
                </tbody>
              </table>
            </div>
          {/each}
        </div>
        <p class="note">{t('cmp.words.time', { n: num(words.words), ms: Math.round(words.ms) })}</p>
      {/if}
    </section>

    <p class="note">{t('cmp.share.caption', { a: num(A.length), b: num(B.length) })}</p>
    <PairedBars rows={yearRows} heading={t('cmp.year')} caption="" nA={A.length} nB={B.length} />
    <PairedBars rows={progRows} heading={t('cmp.prog')} caption="" nA={A.length} nB={B.length} />
    <PairedBars rows={instRows} heading={t('cmp.inst')} caption={t('cmp.inst.note')} nA={A.length} nB={B.length} />
    {#if clusterRows}
      <PairedBars rows={clusterRows} heading={t('cmp.cluster')} caption={t('cmp.cluster.note', { n: CLUSTERS })} nA={A.length} nB={B.length} />
    {:else if !data.mapError}
      <p class="note">{t('cmp.cluster.loading')}</p>
    {/if}
  {/if}
{/if}
