<!-- Header: the app name, the data version, and the navigation between
     lenses. Links are real links (href keeps the selection), so they can be
     opened in a new tab; a plain click switches lens without reloading. -->
<script>
  import { t } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, setLens, hrefFor } from '../data/state.svelte.js'
  import { LENS_LIST } from '../lenses/index.js'

  const current = $derived(app.id ? null : app.lens)

  function go(e, id) {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return // let the browser open a new tab
    e.preventDefault()
    setLens(id)
  }
</script>

<header class="header">
  <div class="masthead">
    <h1><a href={hrefFor({ ...app, lens: 'front', id: null })} onclick={(e) => go(e, 'front')}>{t('app.title')}</a></h1>
    {#if data.meta}<span class="dataver">{t('app.version', { version: data.meta.version })}</span>{/if}
  </div>
  <nav class="nav" aria-label={t('app.nav')}>
    {#each LENS_LIST as l (l.id)}
      <a href={hrefFor({ ...app, lens: l.id, id: null })} aria-current={current === l.id ? 'page' : undefined} onclick={(e) => go(e, l.id)}>{t(l.label)}</a>
    {/each}
  </nav>
</header>
