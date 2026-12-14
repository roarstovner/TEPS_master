<!-- The workspace: the frame around every view of the selection (Liste,
     Trender, Kart, Sammenlign, Sjekk søket). The selection (the search, its word
     forms and the filters) stays in a panel at the side whichever view is
     open, and only the view changes, so that it is plain that the search
     and the filters apply to every view. On a phone the search is on top and
     the filters are in a dialog behind a button.

     Above the view: a tab for each view (real links that keep the
     selection), then one line that every view shares: the count, the
     filters in use as chips, and the download of the selection. The view
     itself comes as `children`. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { app, view, setLens, hrefFor, setFormTicked, filterCount } from '../data/state.svelte.js'
  import { meaning } from '../meaning/client.svelte.js'
  import { VIEWS } from '../lenses/index.js'
  import { media } from './media.svelte.js'
  import SearchBox from './SearchBox.svelte'
  import WordForms from './WordForms.svelte'
  import FilterPanel from './FilterPanel.svelte'
  import ActiveFilters from './ActiveFilters.svelte'
  import DownloadButton from './DownloadButton.svelte'

  let { children } = $props()

  const isMeaning = $derived(app.selection.mode === 'meaning')
  const terms = $derived(isMeaning ? [] : (view.result?.terms ?? []))
  // the term lists in Trends search with their own terms, not with the search box
  const searchUnused = $derived(app.lens === 'trends' && !!app.terms && app.selection.q.trim() !== '')

  // "Ordformer: lesing (55), matematikk (31)" for the folded word-forms panel,
  // and how many forms are unticked (so that a narrowed search is not hidden)
  const forms = (x) => x.groups.reduce((n, g) => n + g.forms.length, 0)
  const formsSummary = $derived(terms.map((x) => `${x.text} (${num(forms(x))})`).join(', '))
  const nOff = $derived(terms.reduce((n, x) => n + x.groups.reduce((m, g) => m + g.forms.filter((f) => !f.on).length, 0), 0))

  // how long the search took, as a tooltip on the counts line
  const time = $derived(
    isMeaning
      ? meaning.scores ? t('meaning.time', { embed: Math.round(meaning.ms.embed), rank: Math.round(meaning.ms.rank) }) : ''
      : view.result ? t('list.time', { ms: Math.round(view.result.ms) }) : '',
  )

  // the filter dialog on a phone
  let dialog = $state()
  const nFilters = $derived(filterCount())

  function go(e, id) {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return // let the browser open a new tab
    e.preventDefault()
    setLens(id)
  }

  /** The link before the panel: on to the view (the panel has about 40 tab stops). */
  function skipPanel(e) {
    e.preventDefault()
    document.getElementById('view-tabs')?.querySelector('[aria-current="page"]')?.focus()
  }
</script>

{#snippet search()}
  <SearchBox />
  {#if searchUnused}<p class="note search-unused">{t('ws.searchUnused')}</p>{/if}
  {#if terms.length}
    <details class="wf-fold">
      <summary>{t('ws.forms', { list: formsSummary })}{#if nOff}, <span class="warn-inline">{t('ws.formsOff', { n: num(nOff) })}</span>{/if}</summary>
      <WordForms {terms} ontoggle={setFormTicked} />
    </details>
  {/if}
{/snippet}

<div class="workspace" class:wide={media.wide}>
  {#if media.wide}
    <a class="skip-inline" href="#view-tabs" onclick={skipPanel}>{t('ws.skipPanel')}</a>
    <aside class="ws-panel" aria-label={t('ws.panel')}>
      <h2 class="ws-head">{t('ws.search')}</h2>
      {@render search()}
      <FilterPanel />
    </aside>
  {:else}
    <div class="ws-top">
      {@render search()}
      <button type="button" class="ws-filterbtn" onclick={() => dialog.showModal()}>{nFilters ? t('filter.button', { n: nFilters }) : t('filter.button0')}</button>
      <dialog bind:this={dialog} class="sheet" aria-label={t('filter.heading')}>
        <FilterPanel />
        <button type="button" class="primary" onclick={() => dialog.close()}>{t('filter.close')} ({num(view.hits.length)})</button>
      </dialog>
    </div>
  {/if}

  <div class="ws-main">
    <nav id="view-tabs" class="view-tabs" aria-label={t('ws.views')}>
      {#each VIEWS as l (l.id)}
        <a href={hrefFor({ ...app, lens: l.id, id: null })} aria-current={app.lens === l.id ? 'page' : undefined} onclick={(e) => go(e, l.id)}>{t(l.label)}</a>
      {/each}
    </nav>
    <div class="ws-sheet">
      <div class="ws-bar">
        <p class="ws-count" title={time || undefined}>{view.counts}</p>
        <DownloadButton />
      </div>
      <ActiveFilters />
      <div class="view" class:wide={app.lens === 'map'} id="view">
        {@render children()}
      </div>
    </div>
  </div>
</div>
