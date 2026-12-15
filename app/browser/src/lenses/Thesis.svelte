<!-- One thesis (?id=<nva id>), also as a permalink opened directly: it shows
     what the theses table holds at once and the abstracts when they have
     loaded. Title, authors (plain text, no student pages), institution,
     programme, year, language, both abstracts with the search hits marked,
     keywords (a click searches), supervisors (a click filters), department,
     course, the signals that found it, links to NVA and Brage, a permalink,
     a citation, a link for reporting a wrong classification, and the 10 most
     similar theses (neighbours.bin, #53). Esc goes back to the list. -->
<script>
  import { t, longDate } from '../data/i18n.js'
  import { data, ensureNeighbours } from '../data/data.svelte.js'
  import { app, view, closeThesis, openThesis, hrefFor, searchFor, filterSupervisor } from '../data/state.svelte.js'
  import { highlight } from '../search/snippet.js'
  import { splitMulti } from '../data/load.js'
  import { signalsOf } from '../data/filters.js'
  import { citeParts, citeText } from '../data/cite.js'
  import Marked from '../lib/Marked.svelte'
  import { risRecord, bibEntry } from '../download/refs.js'
  import { saveFile } from '../download/save.js'

  const METHODS = 'https://github.com/roarstovner/TEPS_master/blob/main/methods.qmd'
  const ISSUES = 'https://github.com/roarstovner/TEPS_master/issues/new'

  const th = $derived(data.theses.find((x) => x.id === app.id))
  // keyboard and screen-reader users: the page changed, so focus moves to its heading
  let heading = $state()
  $effect(() => {
    if (heading) heading.focus({ preventScroll: true })
  })
  const texts = $derived(data.texts?.get(app.id))
  const inst = $derived(data.meta?.institutions.find((i) => i.code === th?.institution))
  const programme = $derived(th?.programme === 'unknown' ? t('programme.unknown') : th?.programme)
  const handles = $derived(splitMulti(th?.handle))
  const signals = $derived(th ? signalsOf(th).map((c) => ({ code: c, label: data.meta?.signals.find((s) => s.code === c)?.label ?? c })) : [])
  // the 10 most similar theses (neighbours.bin, loaded when a thesis opens)
  $effect(() => {
    if (data.theses.length) ensureNeighbours()
  })
  const similar = $derived.by(() => {
    const nb = data.neighbours
    if (!nb || !th) return null
    const out = []
    for (let r = 0; r < nb.k; r++) {
      const other = data.theses[nb.indices[th.row * nb.k + r]]
      if (other && other.id !== th.id) out.push(other)
    }
    return out
  })
  const instLabel = (code) => data.meta?.institutions.find((i) => i.code === code)?.label ?? code
  const openSimilar = (e, id) => {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    openThesis(id)
  }
  const lang = $derived(th && th.language !== 'other' ? t(`lang.${th.language}`).toLowerCase() : null)

  // the back link keeps the selection; a direct link has none, so the List
  const backHref = $derived(hrefFor({ ...app, lens: app.lens === 'front' ? 'list' : app.lens, id: null }))
  const permalink = $derived(`${location.origin}${location.pathname}?id=${encodeURIComponent(app.id)}`)
  const keywordHref = (k) => hrefFor({ ...app, lens: 'list', id: null, selection: { ...app.selection, q: keywordQuery(k), off: {} } })
  const supHref = (name) => hrefFor({ ...app, lens: 'list', id: null, selection: { ...app.selection, filters: { ...app.selection.filters, sup: [name] } } })

  /** A keyword as a search: several words become a phrase. */
  const keywordQuery = (k) => (/\s/.test(k.trim()) ? `"${k.trim()}"` : k.trim())

  const reportHref = $derived.by(() => {
    if (!th) return ISSUES
    const p = {
      title: th.title,
      id: th.id,
      institution: inst?.name ?? th.institution,
      year: th.year,
      programme,
      signals: signals.map((s) => s.code).join(', '),
      link: permalink,
    }
    const q = `title=${encodeURIComponent(t('thesis.reportTitle', p))}&body=${encodeURIComponent(t('thesis.reportBody', p))}`
    return `${ISSUES}?${q}`
  })

  // short messages after "Kopier lenke" and "Kopier sitatet" (read out by the live region)
  let said = $state('')
  async function copy(text, ok) {
    try {
      await navigator.clipboard.writeText(text)
      said = ok
    } catch {
      said = t('thesis.copyFailed')
    }
    setTimeout(() => (said = ''), 3000)
  }

  /** One reference as a file: RIS or BibTeX (for the reference manager). */
  function reference(kind) {
    const name = (code) => data.meta?.institutions.find((i) => i.code === code)?.name ?? code
    const stem = `oppgave_${th.id.slice(0, 12)}`
    if (kind === 'ris') saveFile(`${stem}.ris`, risRecord(th, texts, name) + '\r\n', 'application/x-research-info-systems')
    else saveFile(`${stem}.bib`, bibEntry(th, texts, name) + '\n', 'application/x-bibtex')
  }

  const keyword = (e, k) => {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    searchFor(keywordQuery(k))
  }
  const supervisor = (e, name) => {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    filterSupervisor(name)
  }
  const back = (e) => {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    closeThesis()
  }

  /** Esc closes the page (not while a field or the citation box has the key). */
  function keys(e) {
    if (e.key !== 'Escape' || e.defaultPrevented) return
    if (e.target?.closest?.('details[open]')) return
    if (document.querySelector('dialog[open]')) return // Esc belongs to the dialog
    closeThesis()
  }
</script>

<svelte:window onkeydown={keys} />

<p><a class="backlink" href={backHref} onclick={back}>← {t('thesis.back')}</a></p>

{#if th}
  <article class="thesis">
    <h2 tabindex="-1" bind:this={heading}><Marked segments={highlight(th.title, view.marker)} /></h2>
    {#if th.title_alt}<p class="alt-title"><span class="note">{t('thesis.altTitle')}:</span> <Marked segments={highlight(th.title_alt, view.marker)} /></p>{/if}

    <dl class="facts">
      {#if th.authors.length}<dt>{t('thesis.authors')}</dt><dd>{th.authors.join(', ')}</dd>{/if}
      <dt>{t('thesis.institution')}</dt><dd>{inst?.name ?? th.institution}</dd>
      <dt>{t('thesis.programme')}</dt><dd>{programme}</dd>
      <dt>{t('thesis.year')}</dt><dd>{th.year}</dd>
      <dt>{t('thesis.language')}</dt><dd>{t(`lang.${th.language}`)}</dd>
      {#if th.department}<dt>{t('thesis.department')}</dt><dd>{th.department}</dd>{/if}
      {#if th.course}<dt>{t('thesis.course')}</dt><dd>{th.course}</dd>{/if}
      {#if th.supervisors.length}
        <dt>{t('thesis.supervisors')}</dt>
        <dd>
          {#each th.supervisors as name, i (name)}{i ? ', ' : ''}<a href={supHref(name)} title={t('thesis.supervisorHint')} onclick={(e) => supervisor(e, name)}>{name}</a>{/each}
        </dd>
      {/if}
    </dl>

    <section aria-labelledby="h-abs">
      <h3 id="h-abs">{lang ? t('thesis.abstractIn', { lang }) : t('thesis.abstract')}</h3>
      {#if !data.texts}
        <p class="loading">{t('thesis.abstractLoading')}</p>
      {:else if texts?.abstract}
        <p class="abstract"><Marked segments={highlight(texts.abstract, view.marker)} /></p>
      {:else if th.embargo}
        <p class="hint">{t('thesis.embargo', { date: longDate(th.embargo) })}</p>
      {:else}
        <p class="hint">{t('thesis.abstractNone')}</p>
      {/if}
    </section>
    {#if texts?.abstract_alt}
      <section aria-labelledby="h-alt">
        <h3 id="h-alt">{t('thesis.abstractAlt')}</h3>
        <p class="abstract"><Marked segments={highlight(texts.abstract_alt, view.marker)} /></p>
      </section>
    {/if}

    {#if th.keywords.length}
      <section aria-labelledby="h-kw">
        <h3 id="h-kw">{t('thesis.keywords')}</h3>
        <ul class="chips">
          {#each th.keywords as k (k)}
            <li><a class="chip" href={keywordHref(k)} title={t('thesis.keywordHint')} onclick={(e) => keyword(e, k)}>{k}</a></li>
          {/each}
        </ul>
      </section>
    {/if}

    <section aria-labelledby="h-found">
      <h3 id="h-found">{t('thesis.found')}</h3>
      <p>
        {#each signals as s, i (s.code)}{i ? ', ' : ''}<span class="signal" title={s.code}>{s.label}</span>{/each}
      </p>
      <p class="note">{t('thesis.foundExplain')} <a href={METHODS}>{t('thesis.foundMore')}</a>.</p>
    </section>

    <section aria-labelledby="h-links">
      <h3 id="h-links">{t('thesis.links')}</h3>
      <ul class="plain">
        {#if th.url}<li><a href={th.url}>{t(th.has_pdf ? 'thesis.nva' : 'thesis.nvaNoPdf')}</a></li>{/if}
        {#each handles as h (h)}<li><a href={`https://hdl.handle.net/${h}`}>{t('thesis.brage', { handle: h })}</a></li>{/each}
        <li><button type="button" onclick={() => copy(permalink, t('thesis.copied'))}>{t('thesis.copy')}</button></li>
        <li><a href={reportHref}>{t('thesis.report')}</a></li>
      </ul>
      <details class="cite">
        <summary>{t('thesis.cite')}</summary>
        {#if inst}
          <p class="citation">{#each citeParts(th, inst.label) as p, i (i)}{#if p.italic}<i>{p.text}</i>{:else}{p.text}{/if}{/each}</p>
          <button type="button" onclick={() => copy(citeText(th, inst.label), t('thesis.citeCopied'))}>{t('thesis.citeCopy')}</button>
        {/if}
      </details>
      <p class="refs">
        <button type="button" onclick={() => reference('ris')}>{t('dl.refRis')}</button>
        <button type="button" onclick={() => reference('bibtex')}>{t('dl.refBib')}</button>
      </p>
      <p class="note" role="status">{said}</p>
    </section>

    <section aria-labelledby="h-sim">
      <h3 id="h-sim">{t('thesis.similar')}</h3>
      <p class="note">{t('thesis.similarNote')}</p>
      {#if !th.has_abstract}<p class="note">{t('thesis.similarTitleOnly')}</p>{/if}
      {#if !similar}
        <p class="loading">{t('thesis.similarLoading')}</p>
      {:else if !similar.length}
        <p class="hint">{t('thesis.similarNone')}</p>
      {:else}
        <ol class="similar-list">
          {#each similar as s (s.id)}
            <li>
              <a href={hrefFor({ ...app, id: s.id })} onclick={(e) => openSimilar(e, s.id)}>{s.title}</a>
              <div class="meta">{instLabel(s.institution)} · {s.programme === 'unknown' ? t('programme.unknown') : s.programme} · {s.year}</div>
            </li>
          {/each}
        </ol>
      {/if}
    </section>
  </article>
{:else if data.status === 'done' || data.status === 'texts'}
  <p class="hint">{t('thesis.notFound')}</p>
{:else}
  <p class="loading">{t('thesis.loading')}</p>
{/if}
