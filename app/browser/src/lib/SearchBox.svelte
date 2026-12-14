<!-- The search box, bound to the selection's query (app.selection.q), with
     a short syntax help and a status line: "Bygger søkeindeks …" until the
     abstracts are searchable, the parser's warnings, and errors. Used on the
     Front (big) and on the List. Enter calls `onsubmit` (the Front opens the
     List).

     A switch next to it chooses the kind of search: Ord (the keyword search)
     or Betydning (meaning search, #53). In Betydning mode the box is a text
     area for a pasted idea (up to 2 000 characters), the visitor is asked
     before the language model is downloaded the first time, and the number
     of hits (50, 100, 200) is chosen here. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, view, setMode, setLens, hrefFor } from '../data/state.svelte.js'
  import { engine } from '../search/client.svelte.js'
  import { MAX_TERMS } from '../search/query.js'
  import { meaning, startMeaning, MODEL_MB } from '../meaning/client.svelte.js'
  import { SIZES, MAX_QUERY } from '../data/url.js'

  let { big = false, onsubmit = null } = $props()

  // the help page is a lens; a plain click switches to it, the link stays a real link
  function openHelp(e) {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    setLens('help')
  }

  // syntax examples and what they do (the examples are not translated)
  const HELP = [
    ['lesing matematikk', 'search.help.and'],
    ['motivasjon OR mestring', 'search.help.or'],
    ['mobbing -barnehage', 'search.help.not'],
    ['"tilpasset opplæring"', 'search.help.phrase'],
    ['"lesing"', 'search.help.exact'],
    ['digital*', 'search.help.prefix'],
    ['LK20-fag', 'search.help.hyphen'],
  ]

  const isMeaning = $derived(app.selection.mode === 'meaning')
  const building = $derived(!isMeaning && data.status !== 'error' && data.theses.length > 0 && engine.phase !== 'full')
  const warnings = $derived(isMeaning ? [] : (view.result?.warnings ?? []))
  // the question before the first download (not asked again once the model is cached)
  const asking = $derived(isMeaning && meaning.phase === 'idle' && !meaning.cached)
  const mb = (bytes) => num(Math.round(bytes / 1e6))
  const rows = $derived(app.selection.q.length > 90 || app.selection.q.includes('\n') ? 5 : 2)

  function submit(e) {
    e.preventDefault()
    onsubmit?.()
  }

  /** Enter sends (as in the word box); Shift+Enter makes a new line. */
  function enter(e) {
    if (e.key === 'Enter' && !e.shiftKey) submit(e)
  }

  const go = () => data.meta && startMeaning(data.meta.version, data.theses.length)
</script>

<div class="searchbox" class:big>
  <div class="modeswitch seg" role="group" aria-label={t('meaning.mode')}>
    <button type="button" aria-pressed={!isMeaning} title={t('meaning.mode.wordsHint')} onclick={() => setMode('words')}>{t('meaning.mode.words')}</button>
    <button type="button" aria-pressed={isMeaning} title={t('meaning.mode.meaningHint')} onclick={() => setMode('meaning')}>{t('meaning.mode.meaning')}</button>
  </div>
  <form role="search" onsubmit={submit}>
    {#if isMeaning}
      <textarea
        aria-label={t('meaning.label')}
        placeholder={t('meaning.placeholder')}
        maxlength={MAX_QUERY}
        {rows}
        bind:value={app.selection.q}
        onkeydown={enter}
        aria-describedby="search-status"
      ></textarea>
    {:else}
      <input type="search" aria-label={t('search.label')} placeholder={t('search.placeholder')} bind:value={app.selection.q} aria-describedby="search-status" />
    {/if}
  </form>
  <div id="search-status" class="search-status">
    {#if engine.error}<p class="fail">{t('search.error')}</p>{/if}
    {#if building}<p class="note">{t('search.building')}</p>{/if}
    {#each warnings as w (w)}<p class="warn">{t(`search.warn.${w}`, { n: MAX_TERMS })}</p>{/each}
    {#if isMeaning}
      {#if asking}
        <div class="consent" role="group" aria-labelledby="consent-h">
          <strong id="consent-h">{t('meaning.consent.title')}</strong>
          <p>{t('meaning.consent.text', { model: 'multilingual-e5-small', mb: MODEL_MB })}</p>
          <button type="button" class="primary" onclick={go}>{t('meaning.consent.go')}</button>
          <button type="button" onclick={() => setMode('words')}>{t('meaning.consent.cancel')}</button>
        </div>
      {:else if meaning.phase === 'loading'}
        {#if meaning.total}
          <p class="note" role="status">{t('meaning.loading', { loaded: mb(meaning.loaded), total: mb(meaning.total) })}</p>
          <progress max={meaning.total} value={meaning.loaded} aria-label={t('meaning.loading', { loaded: mb(meaning.loaded), total: mb(meaning.total) })}></progress>
        {:else}
          <p class="note" role="status">{t('meaning.starting')}</p>
        {/if}
      {:else if meaning.phase === 'error'}
        <p class="fail">{t('meaning.error', { message: meaning.error })} <button type="button" onclick={go}>{t('meaning.retry')}</button></p>
      {/if}
      <p class="note">{t('meaning.explain')}</p>
      <div class="meaning-row">
        <label>
          {t('meaning.size')}
          <select bind:value={app.selection.n}>
            {#each SIZES as n (n)}<option value={n}>{n}</option>{/each}
          </select>
          {t('meaning.size.unit')}
        </label>
        {#if app.selection.q.length > 1500}<span class="note">{t('meaning.count', { n: num(app.selection.q.length), max: num(MAX_QUERY) })}</span>{/if}
        {#if meaning.busy}<span class="note" role="status">{t('meaning.busy')}</span>{/if}
      </div>
    {/if}
  </div>
  {#if !isMeaning}
    <details class="search-help">
      <summary>{t('search.help')}</summary>
      <dl>
        {#each HELP as [example, key] (example)}
          <dt><code>{example}</code></dt>
          <dd>{t(key)}</dd>
        {/each}
      </dl>
      <p>{t('search.help.forms')}</p>
      <p>{t('search.help.rank')}</p>
      <p><a href={hrefFor({ ...app, lens: 'help', id: null })} onclick={openHelp}>{t('search.help.more')}</a></p>
    </details>
  {/if}
</div>
