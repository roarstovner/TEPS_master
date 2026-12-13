<!-- The filters in use as removable chips above the list. Each chip is a
     button that removes just that value; the label says what it is. -->
<script>
  import { t } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, toggleFilter, setFilter } from '../data/state.svelte.js'
  import { parseYears } from '../data/filters.js'

  const f = $derived(app.selection.filters)
  const inst = (c) => data.meta?.institutions.find((i) => i.code === c)?.label ?? c
  const prog = (c) => (c === 'unknown' ? t('programme.unknown') : c)
  const sig = (c) => data.meta?.signals.find((s) => s.code === c)?.label ?? c

  const clusterLabel = (v) => {
    if (v === '-1') return t('filter.chip.cluster.none')
    const c = data.map?.clusters.find((x) => String(x.id) === v)
    return t('filter.chip.cluster', { words: c ? c.words.slice(0, 3).join(', ') : v })
  }

  // [{ key, value, label }] in the order of the panel
  const chips = $derived.by(() => {
    const out = []
    const y = parseYears(f.y)
    if (y) out.push({ key: 'y', value: null, label: t('filter.chip.year', { range: `${y[0] ?? ''}–${y[1] ?? ''}` }) })
    for (const v of f.inst ?? []) out.push({ key: 'inst', value: v, label: inst(v) })
    for (const v of f.prog ?? []) out.push({ key: 'prog', value: v, label: prog(v) })
    for (const v of f.lang ?? []) out.push({ key: 'lang', value: v, label: t(`lang.${v}`) })
    if (f.authors2?.length) out.push({ key: 'authors2', value: null, label: t('filter.authors2') })
    if (f.abstract?.length) out.push({ key: 'abstract', value: null, label: t('filter.abstract') })
    for (const v of f.signal ?? []) out.push({ key: 'signal', value: v, label: sig(v) })
    for (const v of f.sup ?? []) out.push({ key: 'sup', value: v, label: t('filter.chip.sup', { name: v }) })
    for (const v of f.cluster ?? []) out.push({ key: 'cluster', value: v, label: clusterLabel(v) })
    if (f.lasso?.length) out.push({ key: 'lasso', value: null, label: t('filter.chip.lasso') })
    return out
  })

  const remove = (c) => (c.value === null ? setFilter(c.key, []) : toggleFilter(c.key, c.value))
</script>

{#if chips.length}
  <ul class="chips" aria-label={t('filter.active')}>
    {#each chips as c (c.key + '|' + c.value)}
      <li><button type="button" class="chip" aria-label={t('filter.remove', { label: c.label })} onclick={() => remove(c)}>{c.label} <span aria-hidden="true">×</span></button></li>
    {/each}
  </ul>
{/if}
