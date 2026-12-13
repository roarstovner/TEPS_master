<!-- The filters (#45): year range, institution, programme, language, two
     authors, has abstract, signal and supervisor, each value with its count
     among the search hits (view.facets), and a button that clears them. The
     filters live in app.selection.filters (so in the URL). The List puts
     this panel in a sidebar, or in a dialog on a phone. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, view, setFilter, toggleFilter, clearFilters, filterCount } from '../data/state.svelte.js'
  import { LANGUAGES, parseYears, yearsValue, allSupervisors, suggestSupervisors } from '../data/filters.js'
  import CheckList from './CheckList.svelte'

  const f = $derived(app.selection.filters)
  const facets = $derived(view.facets)
  const range = $derived(parseYears(f.y) ?? [null, null])
  const years = $derived.by(() => {
    const [a, b] = data.meta?.years ?? [2022, 2026]
    return Array.from({ length: b - a + 1 }, (_, i) => a + i)
  })

  const count = (map, k) => map.get(k) ?? 0
  const institutions = $derived((data.meta?.institutions ?? []).map((i) => ({ value: i.code, label: i.label, title: i.name, n: count(facets.inst, i.code) })))
  const programmes = $derived((data.meta?.programmes ?? []).map((p) => ({ value: p.code, label: p.code === 'unknown' ? t('programme.unknown') : p.label, n: count(facets.prog, p.code) })))
  const languages = $derived(LANGUAGES.map((l) => ({ value: l, label: t(`lang.${l}`), n: count(facets.lang, l) })))
  const signals = $derived((data.meta?.signals ?? []).map((s) => ({ value: s.code, label: s.label, title: s.code, n: count(facets.signal, s.code) })))

  function setYear(which, value) {
    const v = value ? Number(value) : null
    const [from, to] = range
    const next = which === 'from' ? [v, to] : [from, v]
    if (next[0] && next[1] && next[0] > next[1]) next[which === 'from' ? 1 : 0] = v // keep from <= to
    setFilter('y', yearsValue(next[0], next[1]))
  }

  // supervisor type-ahead
  const everyone = $derived(allSupervisors(data.theses))
  let supText = $state('')
  const suggestions = $derived(suggestSupervisors(everyone, facets.sup, supText).filter((s) => !(f.sup ?? []).includes(s.name)))
  function addSupervisor(name) {
    toggleFilter('sup', name)
    supText = ''
  }
  function supKey(e) {
    if (e.key === 'Enter') {
      e.preventDefault()
      if (suggestions.length) addSupervisor(suggestions[0].name)
    }
  }
</script>

<div class="filters">
  <div class="filters-head">
    <h2>{t('filter.heading')}</h2>
    <button type="button" onclick={clearFilters} disabled={!filterCount()}>{t('filter.reset')}</button>
  </div>

  <fieldset class="years">
    <legend>{t('filter.year')}</legend>
    <label>{t('filter.yearFrom')}
      <select value={range[0] ?? ''} onchange={(e) => setYear('from', e.currentTarget.value)}>
        <option value="">{t('filter.yearAny')}</option>
        {#each years as y (y)}<option value={y}>{y}</option>{/each}
      </select>
    </label>
    <label>{t('filter.yearTo')}
      <select value={range[1] ?? ''} onchange={(e) => setYear('to', e.currentTarget.value)}>
        <option value="">{t('filter.yearAny')}</option>
        {#each years as y (y)}<option value={y}>{y}</option>{/each}
      </select>
    </label>
    <p class="note yearcounts">{t('filter.yearCounts', { list: years.map((y) => `${y}: ${num(count(facets.y, y))}`).join(' · ') })}</p>
  </fieldset>

  <CheckList legend={t('filter.inst')} options={institutions} selected={f.inst} ontoggle={(v) => toggleFilter('inst', v)} />
  <CheckList legend={t('filter.prog')} options={programmes} selected={f.prog} ontoggle={(v) => toggleFilter('prog', v)} />
  <CheckList legend={t('filter.lang')} options={languages} selected={f.lang} ontoggle={(v) => toggleFilter('lang', v)} />

  <fieldset class="checklist">
    <legend>{t('filter.other')}</legend>
    <label class:dim={facets.authors2 === 0}>
      <input type="checkbox" checked={!!f.authors2?.length} onchange={() => setFilter('authors2', f.authors2?.length ? [] : ['1'])} />
      <span class="lab">{t('filter.authors2')}</span><small>{num(facets.authors2)}</small>
    </label>
    <label class:dim={facets.abstract === 0}>
      <input type="checkbox" checked={!!f.abstract?.length} onchange={() => setFilter('abstract', f.abstract?.length ? [] : ['1'])} />
      <span class="lab">{t('filter.abstract')}</span><small>{num(facets.abstract)}</small>
    </label>
  </fieldset>

  <CheckList legend={t('filter.signal')} options={signals} selected={f.signal} ontoggle={(v) => toggleFilter('signal', v)} />

  <fieldset class="checklist sup">
    <legend>{t('filter.sup')}</legend>
    {#each f.sup ?? [] as name (name)}
      <label class:dim={count(facets.sup, name) === 0}>
        <input type="checkbox" checked onchange={() => toggleFilter('sup', name)} />
        <span class="lab">{name}</span><small>{num(count(facets.sup, name))}</small>
      </label>
    {/each}
    <input type="text" class="supsearch" aria-label={t('filter.supSearch')} aria-describedby="sup-help" placeholder={t('filter.supSearch')} autocomplete="off" bind:value={supText} onkeydown={supKey} />
    <p id="sup-help" class="note">{t('filter.supHelp')}</p>
    {#if supText.trim()}
      {#if suggestions.length}
        <ul class="suggest">
          {#each suggestions as s (s.name)}
            <li><button type="button" class:dim={s.n === 0} onclick={() => addSupervisor(s.name)}>{s.name} <small>{num(s.n)}</small></button></li>
          {/each}
        </ul>
      {:else}
        <p class="note">{t('filter.supNone')}</p>
      {/if}
    {/if}
  </fieldset>
</div>
