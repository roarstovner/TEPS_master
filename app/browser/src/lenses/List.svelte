<!-- List lens: the matching theses as cards, with a sort choice: title with
     the hits marked (a link to the thesis page), authors, institution,
     programme, year, a snippet of the abstract and the supervisors (a click
     filters on that name). Shows 50 cards, then "Vis flere". The search, the
     filters and the counts line are the workspace's (lib/Workspace.svelte).
     Keyboard: / searches, j and k move between the cards, Enter opens one. -->
<script>
  import { tick } from 'svelte'
  import { t, num, longDate } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { meaning } from '../meaning/client.svelte.js'
  import { barWidth } from '../meaning/rank.js'
  import { app, view, ui, PAGE, openThesis, hrefFor, toggleFilter } from '../data/state.svelte.js'
  import { SORTS } from '../data/url.js'
  import { highlight, snippet } from '../search/snippet.js'
  import Marked from '../lib/Marked.svelte'
  import ShortcutsToggle from '../lib/ShortcutsToggle.svelte'

  // a new selection starts again at the first page (not when coming back
  // from a thesis: the key is the same then)
  $effect(() => {
    const key = JSON.stringify([app.selection.q, app.selection.filters, app.selection.off, app.selection.sort, app.selection.mode, app.selection.n])
    if (ui.key !== key) {
      ui.key = key
      ui.shown = PAGE
    }
  })

  const shown = $derived(view.hits.slice(0, ui.shown))
  const label = (code) => data.meta?.institutions.find((i) => i.code === code)?.label ?? code
  const programme = (code) => (code === 'unknown' ? t('programme.unknown') : code)
  const href = (id) => hrefFor({ ...app, id })
  const isMeaning = $derived(app.selection.mode === 'meaning')
  // meaning search: the lowest and highest similarity among the hits (for the bars)
  const range = $derived.by(() => {
    if (!isMeaning || !meaning.scores || !view.hits.length) return [0, 1]
    let lo = Infinity, hi = -Infinity
    for (const th of view.hits) {
      const s = meaning.scores[th.row]
      if (s < lo) lo = s
      if (s > hi) hi = s
    }
    return [lo, hi]
  })
  const sim = (th) => meaning.scores[th.row]
  const decimal = (x) => x.toFixed(2).replace('.', ',')

  function open(e, id) {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    openThesis(id)
  }

  /** Show 50 more cards and put the keyboard focus on the first new one. */
  async function more() {
    const first = ui.shown
    ui.shown += PAGE
    await tick()
    document.querySelectorAll('.thesis-list .title')[first]?.focus()
  }

  /** j and k move the focus between the cards (the title link takes it);
   *  `/` focuses the search box. Ignored while typing in a field. */
  function keys(e) {
    if (!ui.shortcuts || e.ctrlKey || e.metaKey || e.altKey) return
    const tag = e.target?.tagName
    if (['INPUT', 'SELECT', 'TEXTAREA'].includes(tag) || e.target?.isContentEditable) return
    if (e.key === '/') {
      e.preventDefault()
      document.querySelector('.searchbox input[type="search"]')?.focus()
    } else if (e.key === 'j' || e.key === 'k') {
      const links = [...document.querySelectorAll('.thesis-list .title')]
      if (!links.length) return
      const at = links.indexOf(document.activeElement)
      const next = e.key === 'j' ? Math.min(at + 1, links.length - 1) : Math.max(at - 1, 0)
      e.preventDefault()
      links[at < 0 ? 0 : next].focus()
    }
  }
</script>

<svelte:window onkeydown={keys} />

<h2 class="view-title">{t('list.heading')}</h2>
<div class="list-bar">
  <label>
    {t('list.sort')}
    <select bind:value={app.selection.sort}>
      {#each SORTS as s (s)}<option value={s}>{t(`list.sort.${s}`)}</option>{/each}
    </select>
  </label>
</div>

<div class="list-main" id="results">
  {#if data.status === 'meta' || data.status === 'theses' || !view.result}
    <p class="loading">{t('load.theses')}</p>
  {:else if isMeaning && !meaning.scores}
    <!-- the counts line above says what is missing: a text, or the model -->
  {:else if !view.hits.length}
    <p class="hint">{isMeaning ? t('meaning.empty') : t('list.none')}</p>
  {:else}
    <ul class="thesis-list">
      {#each shown as th (th.id)}
        {@const texts = data.texts?.get(th.id)}
        {@const snip = texts ? snippet(texts.abstract, texts.abstract_alt, view.marker) : null}
        <li>
          <a class="title" data-id={th.id} href={href(th.id)} onclick={(e) => open(e, th.id)}><Marked segments={highlight(th.title, view.marker)} /></a>
          {#if th.authors.length}<div class="authors">{th.authors.join(', ')}</div>{/if}
          <div class="meta">{label(th.institution)} · {programme(th.programme)} · {th.year}{#if isMeaning && meaning.scores}
              <span class="sim" title={t('meaning.simTitle', { cos: decimal(sim(th)) })}><span class="bar" aria-hidden="true"><i style="width: {Math.round(barWidth(sim(th), range[0], range[1]) * 100)}%"></i></span>{t('meaning.sim')} {decimal(sim(th))}</span>
            {/if}</div>
          {#if snip}
            <p class="snippet" title={snip.alt ? t('list.altAbstract') : undefined}><Marked segments={snip.segments} /></p>
          {:else if th.embargo}
            <p class="note embargo">{t('list.embargo', { date: longDate(th.embargo) })}</p>
          {/if}
          {#if th.supervisors.length}
            <div class="sups">
              {t('list.supervisors')}{#each th.supervisors as name, i (name)}{i ? ', ' : ''}<button type="button" class="linkish" title={t('list.filterSupervisor', { name })} onclick={() => toggleFilter('sup', name)}>{name}</button>{/each}
            </div>
          {/if}
        </li>
      {/each}
    </ul>
    <p class="note more">
      {t('list.showing', { shown: num(shown.length), n: num(view.hits.length) })}
      {#if shown.length < view.hits.length}<button type="button" onclick={more}>{t('list.more')}</button>{/if}
    </p>
    <p class="note keys">{t('list.keys')} <ShortcutsToggle /></p>
  {/if}
</div>
