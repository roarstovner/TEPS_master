<!-- List lens: the search box with its word forms, and the first 50 theses
     matching the selection, with the hits marked in the titles and a
     snippet of the abstract. Still a skeleton: full cards come in #46,
     filters in #45. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, view, openThesis, hrefFor, setFormTicked } from '../data/state.svelte.js'
  import { SORTS } from '../data/url.js'
  import { highlight, snippet } from '../search/snippet.js'
  import SearchBox from '../lib/SearchBox.svelte'
  import WordForms from '../lib/WordForms.svelte'
  import Marked from '../lib/Marked.svelte'

  const SHOWN = 50
  const shown = $derived(view.hits.slice(0, SHOWN))
  const label = (code) => data.meta?.institutions.find((i) => i.code === code)?.label ?? code
  const programme = (code) => (code === 'unknown' ? t('programme.unknown') : code)
  const href = (id) => hrefFor({ ...app, id })
  const time = $derived(view.result ? t('list.time', { ms: Math.round(view.result.ms) }) : '')

  function open(e, id) {
    e.preventDefault()
    openThesis(id)
  }
</script>

<h2>{t('list.heading')}</h2>
<SearchBox />
<WordForms terms={view.result?.terms ?? []} ontoggle={setFormTicked} />

<div class="list-bar">
  <p class="note" title={time}>{t('list.counts', { shown: num(shown.length), n: num(view.hits.length), total: num(data.theses.length) })}</p>
  <label>
    {t('list.sort')}
    <select bind:value={app.selection.sort}>
      {#each SORTS as s (s)}<option value={s}>{t(`list.sort.${s}`)}</option>{/each}
    </select>
  </label>
</div>

{#if data.status === 'meta' || data.status === 'theses' || !view.result}
  <p class="loading">{t('load.theses')}</p>
{:else if !view.hits.length}
  <p class="hint">{t('list.none')}</p>
{:else}
  <ul class="thesis-list">
    {#each shown as th (th.id)}
      {@const texts = data.texts?.get(th.id)}
      {@const snip = texts ? snippet(texts.abstract, texts.abstract_alt, view.marker) : null}
      <li>
        <a class="title" href={href(th.id)} onclick={(e) => open(e, th.id)}><Marked segments={highlight(th.title, view.marker)} /></a>
        <div class="meta">{label(th.institution)} · {th.year} · {programme(th.programme)}</div>
        {#if snip}
          <p class="snippet" title={snip.alt ? t('list.altAbstract') : undefined}><Marked segments={snip.segments} /></p>
        {/if}
      </li>
    {/each}
  </ul>
{/if}
