<!-- The app shell: skip link, header, the current lens, and a live region
     that announces counts and loading to screen readers. Starts the data
     loading, the search worker and the URL sync. -->
<script>
  import { onMount, tick } from 'svelte'
  import { t } from './data/i18n.js'
  import { data, startLoading, ensureMap } from './data/data.svelte.js'
  import { app, view, ui, startUrlSync, startSearch } from './data/state.svelte.js'
  import { watchMedia } from './lib/media.svelte.js'
  import Header from './lib/Header.svelte'
  import DownloadDialog from './lib/DownloadDialog.svelte'
  import Thesis from './lenses/Thesis.svelte'
  import { LENS_LIST } from './lenses/index.js'

  onMount(() => {
    startLoading()
    const stopSearch = startSearch()
    const stopSync = startUrlSync()
    const stopMedia = watchMedia()
    return () => {
      stopSearch()
      stopSync()
      stopMedia()
    }
  })

  // Scroll: remember where the list was when a thesis opens (before the page
  // changes), start the thesis at the top, and put the list back where it was
  // when the thesis closes (Esc, the back link or the browser's Back).
  let wasOpen = false
  $effect.pre(() => {
    const open = !!app.id
    if (open && !wasOpen) ui.scroll = window.scrollY
    wasOpen = open
  })
  $effect(() => {
    if (app.id) {
      window.scrollTo(0, 0)
    } else {
      const y = ui.scroll
      tick().then(() => window.scrollTo(0, y))
    }
  })

  // the map's data is needed by the Map lens and by the cluster and lasso filters
  $effect(() => {
    const f = app.selection.filters
    if (data.theses.length && (app.lens === 'map' || f.cluster || f.lasso)) ensureMap()
  })

  const Lens = $derived(LENS_LIST.find((l) => l.id === app.lens)?.component)

  // One sentence for the live region: loading progress, then the count.
  const live = $derived(
    data.status === 'theses' ? t('load.theses') : data.status === 'texts' ? t('load.texts') : (app.lens === 'list' || app.lens === 'map') && !app.id ? view.counts : '',
  )
</script>

<a class="skip" href="#main">{t('app.skip')}</a>
<Header />
<main id="main" class="lens" class:wide={app.lens === 'map' && !app.id} tabindex="-1">
  {#if data.status === 'error'}
    <p class="fail">{t('app.error', { message: data.error })} <button onclick={startLoading}>{t('app.retry')}</button></p>
  {:else if app.id}
    <Thesis />
  {:else}
    <Lens />
  {/if}
  {#if data.status === 'texts'}<p class="note">{t('load.texts')}</p>{/if}
</main>
<DownloadDialog />
<div class="sr-only" role="status" aria-live="polite">{live}</div>
