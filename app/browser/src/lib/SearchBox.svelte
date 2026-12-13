<!-- The search box, bound to the selection's query (app.selection.q), with
     a short syntax help and a status line: "Bygger søkeindeks …" until the
     abstracts are searchable, the parser's warnings, and errors. Used on the
     Front (big) and on the List. Enter calls `onsubmit` (the Front opens the
     List). -->
<script>
  import { t } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, view } from '../data/state.svelte.js'
  import { engine } from '../search/client.svelte.js'
  import { MAX_TERMS } from '../search/query.js'

  let { big = false, onsubmit = null } = $props()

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

  const building = $derived(data.status !== 'error' && data.theses.length > 0 && engine.phase !== 'full')
  const warnings = $derived(view.result?.warnings ?? [])

  function submit(e) {
    e.preventDefault()
    onsubmit?.()
  }
</script>

<div class="searchbox" class:big>
  <form role="search" onsubmit={submit}>
    <input type="search" aria-label={t('search.label')} placeholder={t('search.placeholder')} bind:value={app.selection.q} aria-describedby="search-status" />
  </form>
  <div id="search-status" class="search-status">
    {#if engine.error}<p class="fail">{t('search.error')}</p>{/if}
    {#if building}<p class="note">{t('search.building')}</p>{/if}
    {#each warnings as w (w)}<p class="warn">{t(`search.warn.${w}`, { n: MAX_TERMS })}</p>{/each}
  </div>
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
  </details>
</div>
