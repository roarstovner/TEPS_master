<!-- Screening lens ("Utvalg", #50): draws a seeded random sample of the
     current hits, shows one thesis at a time (title, metadata, the abstract
     with the search words marked) and lets the reader tag it i (inkluder),
     e (ekskluder) or m (kanskje), with an optional note. The result panel
     gives the precision of the search with a 95 % Wilson interval, as a
     sentence to copy. The seed is in the URL, the tags in localStorage
     (data/screening.js says under which key). Keys: i, e, m tag and go on;
     left and right arrows move. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, view, ui, setLens, hrefFor } from '../data/state.svelte.js'
  import ShortcutsToggle from '../lib/ShortcutsToggle.svelte'
  import { highlight } from '../search/snippet.js'
  import ActiveFilters from '../lib/ActiveFilters.svelte'
  import Marked from '../lib/Marked.svelte'
  import {
    SAMPLE_SIZES, TAGS, newSeed, sampleIds, summarize, storeKey, loadTags, saveTags,
    precisionSentence, screeningCsv, describeQuery, dec2, CSV_COLUMNS,
  } from '../data/screening.js'
  import { saveFile } from '../download/save.js'

  // a seed in the URL from the start (a link keeps the same sample)
  $effect(() => {
    if (!app.seed) app.seed = newSeed()
  })

  const version = $derived(data.meta?.version ?? '')
  const label = (code) => data.meta?.institutions.find((i) => i.code === code)?.label ?? code
  const waiting = $derived(!data.meta || data.status === 'meta' || data.status === 'theses' || !view.result)

  // the sample: the theses of view.hits whose ids were drawn
  const sample = $derived.by(() => {
    if (waiting || !app.seed) return []
    const byId = new Map(view.hits.map((th) => [th.id, th]))
    return sampleIds([...byId.keys()], app.sample, app.seed).map((id) => byId.get(id))
  })
  const ids = $derived(sample.map((th) => th.id))

  // the tags of this sample, in localStorage under a key from version + selection + seed
  const key = $derived(version && app.seed ? storeKey(version, app.selection, app.seed) : '')
  let cur = $state(0) // the open thesis in the sample
  let tags = $state({})
  let loadedKey = ''
  $effect(() => {
    if (key && key !== loadedKey) {
      loadedKey = key
      tags = loadTags(key)
      cur = 0
    }
  })
  let storageFailed = $state(false)
  const th = $derived(sample[Math.min(cur, sample.length - 1)])
  const texts = $derived(th ? data.texts?.get(th.id) : null)
  const summary = $derived(summarize(ids, tags))
  const sentence = $derived(
    precisionSentence({ selection: app.selection, institutionLabel: label, summary, seed: app.seed, version }),
  )
  const programme = (code) => (code === 'unknown' ? t('programme.unknown') : code)

  /** Tag the open thesis (the same tag again removes it) and go to the next. */
  function tag(code) {
    if (!th) return
    const old = tags[th.id] ?? {}
    const next = { ...old, tag: old.tag === code ? undefined : code }
    set(th.id, next)
    if (next.tag && cur < sample.length - 1) cur++
  }
  function note(text) {
    if (th) set(th.id, { ...(tags[th.id] ?? {}), note: text })
  }
  /** Store one thesis's tag and note (nothing stored when both are empty). */
  function set(id, v) {
    const all = { ...tags }
    if (v.tag || v.note) all[id] = { ...(v.tag ? { tag: v.tag } : {}), ...(v.note ? { note: v.note } : {}) }
    else delete all[id]
    tags = all
    storageFailed = !saveTags(key, all)
  }
  const go = (i) => (cur = Math.max(0, Math.min(i, sample.length - 1)))

  function keys(e) {
    if (!ui.shortcuts || e.ctrlKey || e.metaKey || e.altKey) return
    const tg = e.target?.tagName
    if (['INPUT', 'SELECT', 'TEXTAREA'].includes(tg) || e.target?.isContentEditable) return
    if (document.querySelector('dialog[open]')) return
    if (e.key in TAGS) tag(e.key)
    else if (e.key === 'ArrowRight') go(cur + 1)
    else if (e.key === 'ArrowLeft') go(cur - 1)
    else return
    e.preventDefault()
  }

  function reset() {
    if (!confirm(t('screen.resetConfirm'))) return
    tags = {}
    saveTags(key, {})
    cur = 0
  }
  function newSample() {
    app.seed = newSeed()
  }

  // copy the sentence
  let said = $state('')
  async function copy() {
    try {
      await navigator.clipboard.writeText(sentence)
      said = t('screen.copied')
    } catch {
      said = t('thesis.copyFailed')
    }
    setTimeout(() => (said = ''), 3000)
  }

  const info = () => ({ seed: app.seed, query: app.selection.q, version })
  const csvName = () => `utvalg_${app.seed}_${new Date().toISOString().slice(0, 10)}`
  const downloadCsv = () => saveFile(`${csvName()}.csv`, screeningCsv(sample, tags, info()), 'text/csv;charset=utf-8')
  let building = $state(false)
  async function downloadZip() {
    building = true
    try {
      const { buildScreeningExport } = await import('../download/bundle.js')
      const url = new URL(location.href).href
      const { name, bytes } = await buildScreeningExport({
        sample, tags, summary, sentence, selection: $state.snapshot(app.selection), seed: app.seed, url, version, citation: data.meta.citation, date: new Date(),
        csv: screeningCsv(sample, tags, info()), columns: CSV_COLUMNS,
      })
      saveFile(name, bytes, 'application/zip')
    } finally {
      building = false
    }
  }

  const mark = (th) => (tags[th.id]?.tag ? t(`screen.tag.${tags[th.id].tag}`) : t('screen.tag.none'))
  const live = $derived(th ? t('screen.position', { i: cur + 1, n: sample.length }) : '')
</script>

<svelte:window onkeydown={keys} />

<h2>{t('nav.screening')}</h2>
<p class="hint">{t('screen.intro')}</p>

<div class="scr">
  <p class="scr-selection">
    <strong>{t('screen.selection', { n: num(view.hits.length) })}</strong>
    {t('screen.forQuery', { q: describeQuery(app.selection) })}
    <a href={hrefFor({ ...app, lens: 'list', id: null })} onclick={(e) => { e.preventDefault(); setLens('list') }}>{t('screen.change')}</a>
  </p>
  <ActiveFilters />

  <div class="scr-controls">
    <label>
      {t('screen.size')}
      <select bind:value={app.sample}>
        {#each SAMPLE_SIZES as n (n)}<option value={n}>{n}</option>{/each}
      </select>
    </label>
    <span>{t('screen.seed')}: <strong class="seed">{app.seed}</strong></span>
    <button type="button" onclick={newSample}>{t('screen.newSeed')}</button>
  </div>

  {#if waiting}
    <p class="loading">{t('load.theses')}</p>
  {:else if !sample.length}
    <p class="hint">{t('screen.none')}</p>
  {:else}
    {#if view.hits.length < app.sample}<p class="note">{t('screen.fewer', { n: view.hits.length })}</p>{/if}

    <nav class="scr-progress" aria-label={t('screen.progress')}>
      <ol>
        {#each sample as s, i (s.id)}
          <li>
            <button type="button" class="cell t-{tags[s.id]?.tag ?? 'none'}" aria-current={i === cur ? 'true' : undefined} title={s.title} aria-label={`${i + 1}: ${mark(s)}`} onclick={() => go(i)}>
              <span>{i + 1}</span><b aria-hidden="true" data-tag={tags[s.id]?.tag ?? ''}></b>
            </button>
          </li>
        {/each}
      </ol>
    </nav>

    {#if th}
      <article class="scr-card" aria-labelledby="scr-title">
        <p class="note">{t('screen.position', { i: cur + 1, n: sample.length })}</p>
        <h3 id="scr-title"><Marked segments={highlight(th.title, view.marker)} /></h3>
        <div class="meta">
          {th.authors.join(', ')}{th.authors.length ? ' · ' : ''}{label(th.institution)} · {programme(th.programme)} · {th.year}
          {#if th.url} · <a href={th.url} target="_blank" rel="noopener">{t('thesis.nva')}</a>{/if}
        </div>
        <div class="scr-tags" role="group" aria-label={t('screen.tagGroup')}>
          {#each Object.keys(TAGS) as code (code)}
            <button type="button" class="tagbtn t-{code}" aria-pressed={tags[th.id]?.tag === code} onclick={() => tag(code)}>
              {t(`screen.tag.${code}`)} <kbd>{code}</kbd>
            </button>
          {/each}
        </div>
        {#if !data.texts}
          <p class="loading">{t('thesis.abstractLoading')}</p>
        {:else if texts?.abstract}
          <p class="abstract"><Marked segments={highlight(texts.abstract, view.marker)} /></p>
        {:else}
          <p class="hint">{t('thesis.abstractNone')}</p>
        {/if}
        {#if texts?.abstract_alt}<p class="abstract alt"><Marked segments={highlight(texts.abstract_alt, view.marker)} /></p>{/if}

        <label class="scr-note">
          {t('screen.note')}
          <textarea rows="2" value={tags[th.id]?.note ?? ''} oninput={(e) => note(e.currentTarget.value)}></textarea>
        </label>
        <p class="scr-nav">
          <button type="button" onclick={() => go(cur - 1)} disabled={cur === 0}>← {t('screen.prev')}</button>
          <button type="button" onclick={() => go(cur + 1)} disabled={cur >= sample.length - 1}>{t('screen.next')} →</button>
        </p>
        <p class="note">{t('screen.keys')} <ShortcutsToggle /></p>
      </article>
    {/if}

    <section class="scr-result" aria-labelledby="scr-res">
      <h3 id="scr-res">{t('screen.result')}</h3>
      <p>
        {t('screen.counts', { i: summary.i, e: summary.e, m: summary.m, rest: summary.n - summary.judged })}
      </p>
      {#if summary.precision == null}
        <p class="hint">{t('screen.noPrecision')}</p>
      {:else}
        <p class="scr-p">
          {t('screen.precision')}: <strong>{dec2(summary.precision)}</strong>
          <span>({t('screen.ci')} {dec2(summary.low)}–{dec2(summary.high)}; {t('screen.basedOn', { rated: summary.rated })})</span>
        </p>
        <p class="scr-sentence" id="scr-sentence">{sentence}</p>
        <button type="button" onclick={copy}>{t('screen.copy')}</button>
      {/if}
      <p class="note">{t('screen.precisionOnly')}</p>
      <p class="scr-export">
        <button type="button" onclick={downloadCsv}>{t('screen.csv')}</button>
        <button type="button" onclick={downloadZip} disabled={building}>{t('screen.zip')}</button>
        <button type="button" onclick={reset}>{t('screen.reset')}</button>
      </p>
      {#if storageFailed}<p class="fail">{t('screen.storageFailed')}</p>{/if}
      <p class="note" role="status">{said}</p>
    </section>
  {/if}
</div>
<div class="sr-only" role="status" aria-live="polite">{live}</div>
