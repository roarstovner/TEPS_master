<!-- Front page (the bare URL): the big search box and one honest sentence
     about the data. Typing sets the query; Enter opens the list. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, setLens, hrefFor } from '../data/state.svelte.js'

  const meta = $derived(data.meta)
  const aboutHref = $derived(hrefFor({ ...app, lens: 'about', id: null }))

  // The sentence has a link in it: write it with a marker, split there.
  const parts = $derived(
    meta ? t('front.sentence', { n: num(meta.n_theses), inst: meta.institutions.length, y0: meta.years[0], y1: meta.years[1], about: '\u0000' }).split('\u0000') : ['', ''],
  )
  const before = $derived(parts[0])
  const after = $derived(parts[1] ?? '')

  function goAbout(e) {
    e.preventDefault()
    setLens('about')
  }

  function submit(e) {
    e.preventDefault()
    setLens('list')
  }
</script>

<section class="front">
  <h2>{t('front.heading')}</h2>
  <form onsubmit={submit} role="search">
    <input class="bigsearch" type="search" aria-label={t('front.search')} placeholder={t('front.placeholder')} bind:value={app.selection.q} />
  </form>
  {#if meta}
    <p class="note">{before}<a href={aboutHref} onclick={goAbout}>{t('front.aboutLink')}</a>{after}</p>
  {/if}
</section>
