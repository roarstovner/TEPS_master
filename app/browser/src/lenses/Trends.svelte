<!-- Trends lens (chainlink #48): per year, the SHARE of the theses that match
     the search: hits in that year / all theses of that year under the same
     filters (the denominator, view.universe). One line, or one per programme
     or institution (at most 8). Below the lines a strip shows the coverage
     (authors found / DBH graduates) so that a dip in coverage is not read as
     a dip in the topic. The last year is dashed and hollow ("ufullstendig
     år"); a point whose denominator is under 30 is hollow too. A click on a
     point or a year shows those theses in the List. The same numbers are
     available as a table ("Vis som tabell"). Hand-built SVG; colours from
     the tokens in app.css. -->
<script>
  import DownloadButton from '../lib/DownloadButton.svelte'
  import TermLists from '../lib/TermLists.svelte'
  import { t, num } from '../data/i18n.js'
  import { data, ensureCoverage } from '../data/data.svelte.js'
  import { app, view, showList } from '../data/state.svelte.js'
  import { SPLITS, MEASURES } from '../data/url.js'
  import { SMALL_N, yearList, trend, pickInstitutions, coverageByYear } from '../data/stats.js'

  // the coverage table is loaded once the meta file (its version) is there
  $effect(() => {
    if (data.meta) ensureCoverage()
  })

  const meta = $derived(data.meta)
  const years = $derived(meta ? yearList(meta.years) : [])
  const lastYear = $derived(meta?.last_year_incomplete ? meta.years[1] : null)
  const searching = $derived(app.selection.q.trim() !== '')
  // without a search every share would be 100 %: show counts instead
  // meaning search: always counts (a top-N selection has no meaningful share)
  const meaningMode = $derived(app.selection.mode === 'meaning')
  const measure = $derived(searching && !meaningMode ? app.measure : 'count')
  const split = $derived(app.split)
  const instFilter = $derived(app.selection.filters.inst ?? [])

  const pick = $derived(pickInstitutions(view.universe, instFilter))
  const T = $derived(
    trend({ hits: view.hits, universe: view.universe, years, split, programmeCodes: (meta?.programmes ?? []).map((p) => p.code), instCodes: pick.codes }),
  )

  const instLabel = (code) => meta?.institutions.find((i) => i.code === code)?.label ?? code
  const instName = (code) => meta?.institutions.find((i) => i.code === code)?.name ?? code
  const progLabel = (code) => (code === 'unknown' ? t('programme.unknown') : code)
  // the lines: { key, label, title, colour, points }
  const series = $derived(
    split === 'all'
      ? [{ key: null, label: searching ? t('trend.hits') : t('trend.all'), title: '', colour: 'var(--c1)', points: T.total }]
      : T.series.map((s, i) => ({
          key: s.key,
          label: split === 'inst' ? instLabel(s.key) : progLabel(s.key),
          title: split === 'inst' ? instName(s.key) : '',
          colour: `var(--c${i + 1})`,
          points: s.points,
        })),
  )

  // the coverage of the institutions in the filter (all, when none is chosen)
  const cov = $derived(data.coverage ? coverageByYear(data.coverage, years, instFilter) : null)

  // --- numbers as text ---
  const fmtPct = (x) => (x == null ? '–' : `${x < 0.1 ? (Math.round(x * 1000) / 10).toLocaleString('nb-NO') : Math.round(x * 100)} %`)
  const value = (p) => (measure === 'share' ? p.share : p.n)
  const fmtValue = (p) => (measure === 'share' ? fmtPct(p.share) : num(p.n))
  const isLast = (year) => year === lastYear
  const hollow = (p) => isLast(p.year) || (measure === 'share' && p.small)
  /** "12 av 1 266 oppgaver i 2023" (a share) or "12 oppgaver i 2023" (a count) */
  const ofText = (p) => (measure === 'share' ? t('trend.of', { n: num(p.n), d: num(p.d), year: p.year }) : t('trend.ofCount', { n: num(p.n), year: p.year }))
  const cautions = (p) => [measure === 'share' && p.small && p.d > 0 ? t('trend.small', { limit: SMALL_N }) : '', isLast(p.year) ? t('trend.incomplete', { year: p.year }) : ''].filter(Boolean)

  // --- geometry ---
  let width = $state(600)
  const H = 250
  const M = { l: 52, r: 16, t: 12, b: 38 }
  const bw = $derived((width - M.l - M.r) / Math.max(1, years.length))
  const x = (i) => M.l + (i + 0.5) * bw
  /** A round top for the y axis and about 5 steps up to it. */
  function niceScale(max) {
    if (!(max > 0)) return { top: 1, ticks: [0, 1] }
    const raw = max / 4
    const mag = 10 ** Math.floor(Math.log10(raw))
    const step = [1, 2, 2.5, 5, 10].map((k) => k * mag).find((s) => s >= raw)
    const top = Math.ceil(max / step - 1e-9) * step
    return { top, ticks: Array.from({ length: Math.round(top / step) + 1 }, (_, i) => i * step) }
  }
  const scale = $derived(niceScale(Math.max(0, ...series.flatMap((s) => s.points.map((p) => value(p) ?? 0)))))
  const y = (v) => M.t + (1 - v / scale.top) * (H - M.t - M.b)
  const tick = (v) => (measure === 'share' ? fmtPct(v) : num(v))

  /** The path through the points from index `a` to `b` (inclusive), lifting
   *  the pen over years without a value. */
  function path(points, a, b) {
    let d = ''
    let pen = false
    for (let i = a; i <= b; i++) {
      const v = value(points[i])
      if (v == null) { pen = false; continue }
      d += `${pen ? 'L' : 'M'}${x(i).toFixed(1)},${y(v).toFixed(1)}`
      pen = true
    }
    return d
  }
  const dashedFrom = (points) => (lastYear && points.length > 1 ? points.length - 2 : -1) // the segment into the last year is dashed

  // --- hover and focus: one tooltip per year ---
  let hover = $state(null)
  const flip = $derived(hover != null && x(hover) > width / 2)

  // --- click: the List with that year (and that line) ---
  function pickYear(year, s) {
    const patch = { y: [`${year}-${year}`] }
    if (s?.key) patch[split === 'inst' ? 'inst' : 'prog'] = [s.key]
    showList(patch, true)
  }
  const onKey = (e, year, s) => {
    if (e.key === 'Enter' || e.key === ' ') {
      e.preventDefault()
      pickYear(year, s)
    }
  }

  let asTable = $state(false)

  /** The chart's text description for screen readers: every line, every year. */
  const summary = $derived(series.map((s) => `${s.label}: ` + s.points.map((p) => `${p.year} ${fmtValue(p)}`).join(', ')).join('. '))
  const covBar = (c) => (c.share == null ? 0 : Math.min(c.share, 1))
</script>

<h2>{t('trend.heading')}</h2>
{#if !meta || !data.theses.length}
  <p class="loading">{t('load.theses')}</p>
{:else}
  <!-- two ways to look at the trends: the search as a line chart, or a term list as a heatmap (#55) -->
  <div role="group" aria-label={t('tl.mode')} class="seg trend-controls">
    <span class="note">{t('tl.mode')}</span>
    <button aria-pressed={!app.terms} onclick={() => (app.terms = '')}>{t('tl.mode.chart')}</button>
    <button aria-pressed={!!app.terms} onclick={() => (app.terms ||= 'lk20')}>{t('tl.mode.terms')}</button>
  </div>
{#if app.terms}
  <TermLists />
{:else}
  <p class="dl-row"><DownloadButton /></p>
  <div class="trend-controls">
    <div role="group" aria-label={t('trend.split')} class="seg">
      <span class="note">{t('trend.split')}</span>
      {#each SPLITS as s (s)}
        <button aria-pressed={split === s} onclick={() => (app.split = s)}>{t(`trend.split.${s}`)}</button>
      {/each}
    </div>
    {#if searching && !meaningMode}
      <div role="group" aria-label={t('trend.measure')} class="seg">
        <span class="note">{t('trend.measure')}</span>
        {#each MEASURES as k (k)}
          <button aria-pressed={measure === k} onclick={() => (app.measure = k)}>{t(`trend.measure.${k}`)}</button>
        {/each}
      </div>
    {/if}
  </div>

  <p class="def">
    {#if meaningMode && searching}{t('trend.meaning', { n: num(view.hits.length) })}
    {:else if !searching}{t('trend.def.count', { q: '' })} <span class="hint">{t('trend.hint')}</span>
    {:else if measure === 'share'}{t('trend.def.share', { q: app.selection.q })}
    {:else}{t('trend.def.count', { q: t('trend.def.countQ', { q: app.selection.q }) })}{/if}
  </p>

  {#if !view.universe.length}
    <p class="hint">{t('trend.empty')}</p>
  {:else}
    {#if split !== 'all'}
      <ul class="legend" aria-label={t('trend.split')}>
        {#each series as s (s.key)}<li title={s.title || undefined}><i style:background={s.colour}></i>{s.label}</li>{/each}
      </ul>
    {/if}
    {#if split === 'inst' && pick.limited}
      <p class="note">{pick.fromFilter ? t('trend.limit.filter', { n: pick.codes.length }) : t('trend.limit.top', { n: pick.codes.length })}</p>
    {/if}

    {#if !asTable}
      <div class="chart" bind:clientWidth={width} role="presentation" onpointerleave={() => (hover = null)}>
        <svg {width} height={H + 86} role="group" aria-labelledby="trend-title trend-desc">
          <title id="trend-title">{t('trend.chart')}</title>
          <desc id="trend-desc">{t(`trend.desc.${measure}`, { summary })}</desc>
          {#each scale.ticks as v (v)}
            <line class="grid" x1={M.l} x2={width - M.r} y1={y(v)} y2={y(v)} />
            <text class="axis" x={M.l - 6} y={y(v) + 4} text-anchor="end">{tick(v)}</text>
          {/each}
          {#each years as yr, i (yr)}
            <text class="axis" x={x(i)} y={H - 20} text-anchor="middle">{yr}</text>
            {#if isLast(yr)}<text class="axis small" x={x(i)} y={H - 7} text-anchor="middle">{t('trend.incompleteTag')}</text>{/if}
          {/each}
          {#if hover != null}<line class="cross" x1={x(hover)} x2={x(hover)} y1={M.t} y2={H + 80} />{/if}
          <!-- a wide, invisible target per year (mouse); keyboard users have the points -->
          {#each years as yr, i (yr)}
            <rect class="band" x={M.l + i * bw} y="0" width={bw} height={H + 86} role="presentation" onpointerenter={() => (hover = i)} onclick={() => pickYear(yr, null)} />
          {/each}
          {#each series as s (s.key)}
            {@const cut = dashedFrom(s.points)}
            {#if cut < 0}
              <path class="line" d={path(s.points, 0, s.points.length - 1)} stroke={s.colour} />
            {:else}
              <path class="line" d={path(s.points, 0, cut)} stroke={s.colour} />
              <path class="line dashed" d={path(s.points, cut, s.points.length - 1)} stroke={s.colour} />
            {/if}
          {/each}
          {#each series as s (s.key)}
            {#each s.points as p, i (p.year)}
              {#if value(p) != null}
                <circle
                  class="dot"
                  class:hollow={hollow(p)}
                  cx={x(i)}
                  cy={y(value(p))}
                  r={hover === i ? 6 : 5}
                  stroke={s.colour}
                  fill={hollow(p) ? 'var(--bg)' : s.colour}
                  role="button"
                  tabindex="0"
                  aria-label="{s.label}, {p.year}: {fmtValue(p)}. {ofText(p)}. {cautions(p).join(' ')} {t('trend.click')}"
                  onpointerenter={() => (hover = i)}
                  onfocus={() => (hover = i)}
                  onblur={() => (hover = null)}
                  onclick={(e) => { e.stopPropagation(); pickYear(p.year, s) }}
                  onkeydown={(e) => onKey(e, p.year, s)}
                />
              {/if}
            {/each}
          {/each}
          <!-- coverage strip -->
          <text class="axis" x={M.l - 6} y={H + 20} text-anchor="end">{t('trend.cov.title')}</text>
          {#if cov}
            {#each cov as c, i (c.year)}
              {@const bwid = Math.max(6, Math.min(40, bw - 8))}
              <rect class="track" x={x(i) - bwid / 2} y={H + 26} width={bwid} height="40" rx="2" />
              <rect class="cov" class:dashed={isLast(c.year)} x={x(i) - bwid / 2} y={H + 26 + 40 - 40 * covBar(c)} width={bwid} height={40 * covBar(c)} rx="2" />
              <text class="axis" x={x(i)} y={H + 80} text-anchor="middle">{fmtPct(c.share)}{Math.round(c.share * 100) > 100 ? ' †' : ''}<title>{c.graduates ? t('trend.cov.year', { a: num(c.authors), g: num(c.graduates) }) : t('trend.cov.none')}{Math.round(c.share * 100) > 100 ? '. ' + t('trend.cov.overTip') : ''}</title></text>
            {/each}
          {/if}
        </svg>
        {#if hover != null}
          <div class="tip" style:left="{x(hover) + (flip ? -14 : 14)}px" style:transform={flip ? 'translateX(-100%)' : null}>
            <strong>{years[hover]}{#if isLast(years[hover])} ({t('trend.incompleteTag')}){/if}</strong>
            <table>
              <tbody>
                {#each series as s (s.key)}
                  {@const p = s.points[hover]}
                  <tr>
                    <td><i style:background={s.colour}></i>{s.label}</td>
                    <td class="num">{fmtValue(p)}</td>
                    <td class="note">{ofText(p)}{#if measure === 'share' && p.small && p.d > 0}. {t('trend.small', { limit: SMALL_N })}{/if}</td>
                  </tr>
                {/each}
              </tbody>
            </table>
            {#if cov?.[hover]}<div class="note">{t('trend.cov.title')}: {fmtPct(cov[hover].share)}{Math.round(cov[hover].share * 100) > 100 ? ' †' : ''} ({t('trend.cov.year', { a: num(cov[hover].authors), g: num(cov[hover].graduates) })})</div>{/if}
            <div class="note">{t('trend.click')}</div>
          </div>
        {/if}
      </div>
      <p class="note">{t('trend.cov.note')} {t('trend.cov.over')}</p>
    {:else}
      <p class="note scroll-hint">{t('scroll.hint')}</p>
      <div class="scroll" tabindex="0" role="region" aria-label={t('trend.chart')}>
        <table class="trendtable">
          <caption class="sr-only">{t('trend.chart')}</caption>
          <thead>
            <tr>
              <th scope="col">{t('trend.table.year')}</th>
              {#each series as s (s.key)}<th scope="col" class="num" title={s.title || undefined}>{s.label}</th>{/each}
              <th scope="col" class="num">{t('trend.table.cov')}</th>
            </tr>
          </thead>
          <tbody>
            {#each years as yr, i (yr)}
              <tr>
                <th scope="row">{yr}{#if isLast(yr)} <small>({t('trend.incompleteTag')})</small>{/if}</th>
                {#each series as s (s.key)}
                  {@const p = s.points[i]}
                  <td class="num">
                    <button class="linkish" onclick={() => pickYear(yr, s)} title={t('trend.click')}>{fmtValue(p)}</button>
                    <br /><small class="note">{measure === 'share' ? t('trend.table.cell', { n: num(p.n), d: num(p.d) }) : ''}{#if measure === 'share' && p.small && p.d > 0} · {t('trend.small', { limit: SMALL_N })}{/if}</small>
                  </td>
                {/each}
                <td class="num">{#if cov}{fmtPct(cov[i].share)}{Math.round(cov[i].share * 100) > 100 ? ' †' : ''}<br /><small class="note">{t('trend.cov.year', { a: num(cov[i].authors), g: num(cov[i].graduates) })}</small>{/if}</td>
              </tr>
            {/each}
          </tbody>
        </table>
      </div>
      <p class="note">{t('trend.cov.note')} {t('trend.cov.over')}</p>
    {/if}
    <p><button class="toggle" aria-pressed={asTable} onclick={() => (asTable = !asTable)}>{asTable ? t('trend.tableHide') : t('trend.table')}</button></p>
  {/if}
{/if}
{/if}
