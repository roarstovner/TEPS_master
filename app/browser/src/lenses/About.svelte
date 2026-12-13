<!-- About the data ("Om dataene", chainlink #47): what the data are, how the
     theses were found (the signals), coverage per institution and year as a
     table coloured by coverage (the number is always printed), what is
     missing, and how to cite. Everything that can be computed is computed
     from the loaded data, so the page cannot go out of date. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data, ensureCoverage } from '../data/data.svelte.js'
  import { listState, showList, hrefFor } from '../data/state.svelte.js'
  import { signalsOf } from '../data/filters.js'
  import { yearList, signalCounts, coverageTable, fillRates, unknownProgramme } from '../data/stats.js'

  const m = $derived(data.meta)
  // the coverage table is loaded once the meta file (its version) is there
  $effect(() => {
    if (data.meta) ensureCoverage()
  })

  const years = $derived(m ? yearList(m.years) : [])
  const instLabel = (code) => m?.institutions.find((i) => i.code === code)?.label ?? code
  const instName = (code) => m?.institutions.find((i) => i.code === code)?.name ?? code
  const pct = (x) => (x == null ? '–' : `${Math.round(x * 100)} %`)

  // 2. signals
  const found = $derived(m ? signalCounts(data.theses, m.signals.map((s) => s.code), signalsOf) : new Map())

  // 3. coverage table
  const table = $derived(data.coverage && m ? coverageTable(data.coverage, years, m.institutions.map((i) => i.code)) : null)
  /** Background of a coverage cell: more coverage, more colour. The text
   *  stays --fg and the percentage is printed, so colour is never the only
   *  cue. */
  // a coverage above 100 % is kept as printed but marked with a dagger
  const over = (c) => c?.share != null && Math.round(c.share * 100) > 100
  const dagger = (c) => (over(c) ? ' †' : '')
  const anyOver = $derived(table ? [...table.rows.flatMap((r) => r.cells), ...table.totals, table.grand, ...table.rows.map((r) => r.total)].some(over) : false)
  const shade = (share) => (share == null ? '' : `background: color-mix(in srgb, var(--cell-match) calc(var(--cell-max) * ${Math.round(Math.min(share, 1) * 100)}%), var(--bg))`)

  function go(e, patch) {
    if (e.metaKey || e.ctrlKey || e.shiftKey) return
    e.preventDefault()
    showList(patch, false)
  }
  const cellPatch = (code, y) => ({ inst: [code], y: [`${y}-${y}`] })
  const href = (patch) => hrefFor(listState(patch, false))

  // 4. what is missing
  const unknown = $derived(unknownProgramme(data.theses))
  const topUnknownYear = $derived([...unknown.perYear].sort((a, b) => b[1] - a[1])[0])
  const FEW = 20
  const perInst = $derived.by(() => {
    const c = new Map()
    for (const th of data.theses) c.set(th.institution, (c.get(th.institution) ?? 0) + 1)
    return c
  })
  const few = $derived((m?.institutions ?? []).filter((i) => (perInst.get(i.code) ?? 0) < FEW).map((i) => ({ code: i.code, n: perInst.get(i.code) ?? 0 })))
  const fill = $derived(fillRates(data.theses, data.texts))
  const LOW = 0.8
  const lowAbstract = $derived((m?.institutions ?? []).filter((i) => fill[i.code] && fill[i.code].abstract < LOW))
  const FIELDS = ['abstract', 'abstract_alt', 'supervisors', 'keywords', 'department']
  const fillInst = $derived((m?.institutions ?? []).filter((i) => fill[i.code]))

  // 5. cite
  let copied = $state(false)
  async function copy() {
    try {
      await navigator.clipboard.writeText(m.citation)
      copied = true
      setTimeout(() => (copied = false), 2500)
    } catch {
      copied = false // the text is on the page to select by hand
    }
  }
  const methodsUrl = $derived(m ? `${m.repo}/blob/main/methods.qmd` : '#')
</script>

<h2>{t('about.heading')}</h2>
{#if m}
  <section class="about">
    <h3>{t('about.what.h')}</h3>
    <p>{t('about.what.p1', { from: m.years[0], to: m.years[1], date: m.version.slice(0, 10), n: num(data.theses.length || m.n_theses), inst: m.institutions.length })}</p>
    <p>{t('about.what.p2')}</p>
  </section>

  <section class="about">
    <h3>{t('about.found.h')}</h3>
    <p>{t('about.found.p')}</p>
    <dl class="signals">
      {#each m.signals as s (s.code)}
        <dt><strong>{s.label}</strong> <code>{s.code}</code></dt>
        <dd>{t(`about.signal.${s.code}`)} <span class="note">{t('about.found.n', { n: num(found.get(s.code) ?? 0) })}</span></dd>
      {/each}
    </dl>
    <p>{t('about.found.rules')} <a href={methodsUrl}>{t('about.found.rulesLink')}</a></p>
  </section>

  <section class="about">
    <h3>{t('about.cov.h')}</h3>
    <p>{t('about.cov.lead')}</p>
    {#if data.coverageError}
      <p class="fail">{t('about.cov.error', { message: data.coverageError })}</p>
    {:else if !table}
      <p class="loading">{t('about.cov.loading')}</p>
    {:else}
      <p class="note scroll-hint">{t('scroll.hint')}</p>
      <div class="scroll" tabindex="0" role="region" aria-label={t('about.cov.caption')}>
        <table class="covtable">
          <caption class="sr-only">{t('about.cov.caption')}</caption>
          <thead>
            <tr>
              <th scope="col">{t('about.cov.inst')}</th>
              {#each years as y, i (y)}<th scope="col" class="num">{y}{#if m.last_year_incomplete && i === years.length - 1}*{/if}</th>{/each}
              <th scope="col" class="num">{t('about.cov.all')}</th>
            </tr>
          </thead>
          <tbody>
            {#each table.rows as r (r.code)}
              <tr>
                <th scope="row" title={instName(r.code)}>{instLabel(r.code)}</th>
                {#each r.cells as c, i (years[i])}
                  {#if c}
                    <td class="num" style={shade(c.share)}>
                      <a
                        href={href(cellPatch(r.code, years[i]))}
                        onclick={(e) => go(e, cellPatch(r.code, years[i]))}
                        aria-label="{instLabel(r.code)} {years[i]}: {pct(c.share)}{over(c) ? `, ${t('about.cov.overMark')}` : ''}. {t('about.cov.cell', { a: num(c.authors), g: num(c.graduates) })}"
                        title={t('about.cov.cell', { a: num(c.authors), g: num(c.graduates) })}>{pct(c.share)}{dagger(c)}</a
                      >
                    </td>
                  {:else}
                    <td class="num none" title={t('about.cov.cellNone')}>–</td>
                  {/if}
                {/each}
                <td class="num tot" style={shade(r.total.share)}>{pct(r.total.share)}{dagger(r.total)}</td>
              </tr>
            {/each}
          </tbody>
          <tfoot>
            <tr>
              <th scope="row">{t('about.cov.total')}</th>
              {#each table.totals as c, i (years[i])}<td class="num" style={shade(c.share)} title={t('about.cov.cell', { a: num(c.authors), g: num(c.graduates) })}>{pct(c.share)}{dagger(c)}</td>{/each}
              <td class="num tot" style={shade(table.grand.share)}>{pct(table.grand.share)}{dagger(table.grand)}</td>
            </tr>
          </tfoot>
        </table>
      </div>
      <p>{t('about.cov.why')}</p>
      {#if anyOver}<p class="note">{t('about.cov.over')}</p>{/if}
      {#if m.last_year_incomplete}<p class="note">* {t('about.cov.incomplete', { year: m.years[1] })}</p>{/if}
    {/if}
  </section>

  <section class="about">
    <h3>{t('about.miss.h')}</h3>
    <ul>
      <li>
        {t('about.miss.unknown', { n: num(unknown.n), share: pct(unknown.n / (data.theses.length || 1)), years: topUnknownYear ? t('about.miss.unknownYears', { year: topUnknownYear[0], n: num(topUnknownYear[1]) }) : '' })}
        <a href={href({ prog: ['unknown'] })} onclick={(e) => go(e, { prog: ['unknown'] })}>{t('about.miss.see')}</a>
      </li>
      <li>
        {#if few.length}{t('about.miss.few', { list: few.map((f) => `${instLabel(f.code)} (${f.n ? num(f.n) : t('about.miss.fewNone')})`).join(', ') })}{:else}{t('about.miss.noFew', { n: FEW })}{/if}
      </li>
      <li>
        {#if lowAbstract.length}{t('about.miss.lowAbstract', { pct: `${LOW * 100} %`, list: lowAbstract.map((i) => `${i.label} (${pct(fill[i.code].abstract)})`).join(', ') })}{:else}{t('about.miss.noLowAbstract', { pct: `${LOW * 100} %` })}{/if}
      </li>
      <li>{t('about.miss.sup')}</li>
    </ul>
    <p class="note scroll-hint">{t('scroll.hint')}</p>
    <div class="scroll" tabindex="0" role="region" aria-label={t('about.fill.caption')}>
      <table class="filltable">
        <caption>{t('about.fill.caption')}</caption>
        <thead>
          <tr>
            <th scope="col">{t('about.cov.inst')}</th>
            <th scope="col" class="num">{t('about.fill.n')}</th>
            {#each FIELDS as f (f)}<th scope="col" class="num">{t(`about.fill.${f}`)}</th>{/each}
          </tr>
        </thead>
        <tbody>
          {#each fillInst as i (i.code)}
            <tr>
              <th scope="row" title={i.name}>{i.label}</th>
              <td class="num">{num(fill[i.code].n)}</td>
              {#each FIELDS as f (f)}<td class="num" class:low={fill[i.code][f] != null && fill[i.code][f] < 0.5}>{pct(fill[i.code][f])}</td>{/each}
            </tr>
          {/each}
        </tbody>
      </table>
    </div>
  </section>

  <section class="about">
    <h3>{t('about.cite.h')}</h3>
    <p>{t('about.cite.p')}</p>
    <blockquote class="cite">{m.citation}</blockquote>
    <p>
      <button class="copy" onclick={copy}>{t('about.cite.copy')}</button>
      <span role="status" class="note">{copied ? t('about.cite.copied') : ''}</span>
    </p>
    <dl class="facts">
      <dt>{t('about.version')}</dt><dd>{m.version}</dd>
      <dt>{t('about.repo')}</dt><dd><a href={m.repo}>{m.repo}</a></dd>
      <dt>{t('about.methods.label')}</dt><dd><a href={methodsUrl}>{t('about.methods')}</a></dd>
    </dl>
  </section>
{:else}
  <p class="loading">{t('load.theses')}</p>
{/if}
