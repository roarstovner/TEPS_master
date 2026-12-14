<!-- Header: the app name, the data version, the links to the pages
     (Forside, Søk = the workspace at the view seen last, Om dataene, Hjelp)
     and the switch between the light and the dark theme. The views of the
     selection have their tabs in the workspace. On the front page the board
     runs on below the header, so the header has no rail of its own there.
     Links are real links (href keeps the selection), so they can be opened
     in a new tab; a plain click switches lens without reloading. -->
<script>
  import { t } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, ui, setLens, hrefFor } from '../data/state.svelte.js'
  import { isView } from '../lenses/index.js'
  import ThemeSwitch from './ThemeSwitch.svelte'

  const current = $derived(app.id ? null : isView(app.lens) ? 'search' : app.lens)
  const searchLens = $derived(isView(app.lens) ? app.lens : ui.lastView)
  const LINKS = $derived([
    { id: 'front', lens: 'front', label: 'nav.front' },
    { id: 'search', lens: searchLens, label: 'nav.search' },
    { id: 'about', lens: 'about', label: 'nav.about' },
    { id: 'help', lens: 'help', label: 'nav.help' },
  ])

  function go(e, id) {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return // let the browser open a new tab
    e.preventDefault()
    setLens(id)
  }
</script>

<header class="header" class:on-front={current === 'front'}>
  <div>
    <div class="masthead">
      <h1><a href={hrefFor({ ...app, lens: 'front', id: null })} onclick={(e) => go(e, 'front')}>{t('app.title')}</a></h1>
      {#if data.meta}<span class="dataver">{t('app.version', { version: data.meta.version })}</span>{/if}
    </div>
    <nav class="nav" aria-label={t('app.nav')}>
      {#each LINKS as l (l.id)}
        <a href={hrefFor({ ...app, lens: l.lens, id: null })} aria-current={current === l.id ? 'page' : undefined} onclick={(e) => go(e, l.lens)}>{t(l.label)}</a>
      {/each}
    </nav>
  </div>
  <ThemeSwitch />
</header>
