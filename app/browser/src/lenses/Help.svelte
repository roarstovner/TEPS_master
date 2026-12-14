<!-- Help ("Hjelp", chainlink #58): a plain-Norwegian guide for visitors. What
     the site contains and does not, how to search, the lenses, export,
     Sjekk søket, Begrepslister, the map's clusters, how to cite and how to report
     a wrong classification. The text is in i18n.js (help.*); this file only
     lays it out and links to the lenses. -->
<script>
  import { t } from '../data/i18n.js'
  import { app, setLens, hrefFor } from '../data/state.svelte.js'

  // Sections in order: [id, how many paragraphs]
  const SECTIONS = [
    ['what', 3], ['search', 4], ['forms', 1], ['meaning', 3], ['lenses', 0], ['export', 3],
    ['screening', 2], ['terms', 2], ['map', 2], ['cite', 2], ['report', 2],
  ]
  // The lenses in one or two sentences each
  const LENSES = ['front', 'list', 'trends', 'map', 'compare', 'screening', 'about']

  function go(e, id) {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    setLens(id)
  }
  const range = (n) => Array.from({ length: n }, (_, i) => i + 1)
</script>

<h2>{t('help.heading')}</h2>
<p class="note">{t('help.lead')}</p>

{#each SECTIONS as [id, n] (id)}
  <section class="about">
    <h3>{t(`help.${id}.h`)}</h3>
    {#each range(n) as i (i)}<p>{t(`help.${id}.p${i}`)}</p>{/each}
    {#if id === 'lenses'}
      <dl class="signals">
        {#each LENSES as l (l)}
          <dt><a href={hrefFor({ ...app, lens: l, id: null })} onclick={(e) => go(e, l)}>{t(`nav.${l}`)}</a></dt>
          <dd>{t(`help.lens.${l}`)}</dd>
        {/each}
      </dl>
    {/if}
  </section>
{/each}
