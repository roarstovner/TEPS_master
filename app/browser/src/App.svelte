<!-- The app shell: skip link, header, the current lens, and a live region
     that announces counts and loading to screen readers. Starts the data
     loading, the search worker and the URL sync. -->
<script>
  import { onMount } from 'svelte'
  import { t, num } from './data/i18n.js'
  import { data, startLoading } from './data/data.svelte.js'
  import { app, view, startUrlSync, startSearch } from './data/state.svelte.js'
  import Header from './lib/Header.svelte'
  import Thesis from './lenses/Thesis.svelte'
  import { LENS_LIST } from './lenses/index.js'

  onMount(() => {
    startLoading()
    const stopSearch = startSearch()
    const stopSync = startUrlSync()
    return () => {
      stopSearch()
      stopSync()
    }
  })

  const Lens = $derived(LENS_LIST.find((l) => l.id === app.lens)?.component)

  // One sentence for the live region: loading progress, then the count.
  const live = $derived(
    data.status === 'theses' ? t('load.theses') : data.status === 'texts' ? t('load.texts') : app.lens === 'list' ? t('list.live', { n: num(view.hits.length) }) : '',
  )
</script>

<a class="skip" href="#main">{t('app.skip')}</a>
<Header />
<main id="main" class="lens" tabindex="-1">
  {#if data.status === 'error'}
    <p class="fail">{t('app.error', { message: data.error })} <button onclick={startLoading}>{t('app.retry')}</button></p>
  {:else if app.id}
    <Thesis />
  {:else}
    <Lens />
  {/if}
  {#if data.status === 'texts'}<p class="note">{t('load.texts')}</p>{/if}
</main>
<div class="sr-only" role="status" aria-live="polite">{live}</div>
