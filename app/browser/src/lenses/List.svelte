<!-- List lens: the first 50 theses matching the selection. A skeleton: cards,
     snippets, sorting and filters come in #46 and #45. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, view, openThesis, hrefFor } from '../data/state.svelte.js'

  const SHOWN = 50
  const shown = $derived(view.hits.slice(0, SHOWN))
  const label = (code) => data.meta?.institutions.find((i) => i.code === code)?.label ?? code
  const programme = (code) => (code === 'unknown' ? t('programme.unknown') : code)
  const href = (id) => hrefFor({ ...app, id })

  function open(e, id) {
    e.preventDefault()
    openThesis(id)
  }
</script>

<h2>{t('list.heading')}</h2>
<input type="search" aria-label={t('list.search')} placeholder={t('list.search')} bind:value={app.selection.q} />
<p class="note">{t('list.counts', { shown: num(shown.length), n: num(view.hits.length), total: num(data.theses.length) })}</p>

{#if data.status === 'meta' || data.status === 'theses'}
  <p class="loading">{t('load.theses')}</p>
{:else if !view.hits.length}
  <p class="hint">{t('list.none')}</p>
{:else}
  <ul class="thesis-list">
    {#each shown as th (th.id)}
      <li>
        <a class="title" href={href(th.id)} onclick={(e) => open(e, th.id)}>{th.title}</a>
        <div class="meta">{label(th.institution)} · {th.year} · {programme(th.programme)}</div>
      </li>
    {/each}
  </ul>
{/if}
