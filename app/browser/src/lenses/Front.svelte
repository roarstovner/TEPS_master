<!-- Front page (the bare URL): on the board (app.css), the question, the big
     search box, one honest sentence about the data, example searches and a
     random thesis; below it, on the sheet, short ways in to Trends,
     Map, Compare and About, a small map, and "Stemmer fra oppgavene": titles
     that quote informants. Only meta.json and theses.parquet are needed for
     the first paint; the map picture loads when it is near the screen. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, setLens, hrefFor, openThesis, listStateFor, openList } from '../data/state.svelte.js'
  import { voices } from '../data/voices.js'
  import SearchBox from '../lib/SearchBox.svelte'
  import MapThumb from '../lib/MapThumb.svelte'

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

  // Example searches: each is known to give hits (checked in the browser).
  const EXAMPLES = ['lesing', 'kunstig intelligens', 'skolevegring', 'uteskole', '"tilpasset opplæring"', 'matematikkvansker', 'flerspråklighet', 'kroppsøving']
  const exampleHref = (q) => hrefFor(listStateFor({ q }))
  function go(e, lens) {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    setLens(lens)
  }
  const lensHref = (lens) => hrefFor({ ...app, lens, id: null })

  function randomThesis() {
    const list = data.theses
    if (list.length) openThesis(list[Math.floor(Math.random() * list.length)].id)
  }

  // Voices: all titles with a quotation, in a random order made once; 12 at a time.
  const STEP = 12
  const all = $derived(voices(data.theses))
  const shuffled = $derived.by(() => {
    const a = [...all]
    for (let i = a.length - 1; i > 0; i--) {
      const j = Math.floor(Math.random() * (i + 1))
      ;[a[i], a[j]] = [a[j], a[i]]
    }
    return a
  })
  let shown = $state(STEP)
  const visible = $derived(shuffled.slice(0, shown))
  const instLabel = (code) => meta?.institutions.find((i) => i.code === code)?.label ?? code
  const thesisHref = (id) => hrefFor({ ...app, id })
  function open(e, id) {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    openThesis(id)
  }
</script>

<section class="front">
  <div class="front-board">
    <div class="front-inner">
      <h2>{t('front.heading')}</h2>
      <SearchBox big onsubmit={() => setLens('list')} />
      {#if meta}
        <p class="note">{before}<a href={aboutHref} onclick={goAbout}>{t('front.aboutLink')}</a>{after}</p>

        <div class="front-examples">
          <ul class="chips" aria-label={t('front.examples')}>
            {#each EXAMPLES as q (q)}
              <li><a class="chip" href={exampleHref(q)} onclick={(e) => { if (!(e.metaKey || e.ctrlKey || e.shiftKey)) { e.preventDefault(); openList({ q }) } }}>{q.replaceAll('"', '')}</a></li>
            {/each}
            <li><button type="button" class="chip" title={t('front.randomHint')} onclick={randomThesis} disabled={!data.theses.length}>{t('front.random')}</button></li>
          </ul>
        </div>
      {/if}
    </div>
  </div>
  {#if meta}
    <div class="front-inner">
      <div class="front-go">
        <MapThumb />
        <ul class="goto">
          {#each ['trends', 'map', 'compare', 'about'] as lens (lens)}
            <li><a href={lensHref(lens)} onclick={(e) => go(e, lens)}>{t(`nav.${lens}`)}</a><span>{t(`front.go.${lens}`)}</span></li>
          {/each}
        </ul>
      </div>

      {#if all.length}
        <section class="voices" aria-labelledby="voices-h">
          <h3 id="voices-h">{t('front.voices')}</h3>
          <p class="note">{t('front.voices.intro', { n: num(all.length) })}</p>
          <ul class="voice-list">
            {#each visible as v (v.thesis.id)}
              <li>
                <a href={thesisHref(v.thesis.id)} onclick={(e) => open(e, v.thesis.id)}>
                  <span class="quote">{v.quote}</span>
                  {#if v.rest}<span class="rest">{v.rest}</span>{/if}
                  <small>{t('front.voices.from', { inst: instLabel(v.thesis.institution), year: v.thesis.year })}</small>
                </a>
              </li>
            {/each}
          </ul>
          {#if shown < shuffled.length}
            <p><button type="button" class="toggle" onclick={() => (shown += STEP)}>{t('front.voices.more')}</button></p>
          {/if}
        </section>
      {/if}
    </div>
  {/if}
</section>
