<!-- About the data: the data version, when it was built, how to cite. More
     (signals, coverage chart, what is missing) comes in #47. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  const m = $derived(data.meta)
</script>

<h2>{t('about.heading')}</h2>
{#if m}
  <dl class="facts">
    <dt>{t('about.version')}</dt><dd>{m.version}</dd>
    <dt>{t('about.built')}</dt><dd>{m.built}</dd>
    <dt>{t('about.n')}</dt><dd>{num(m.n_theses)}</dd>
    <dt>{t('about.years')}</dt>
    <dd>{m.years[0]}–{m.years[1]}{#if m.last_year_incomplete} ({t('about.lastIncomplete')}){/if}</dd>
    <dt>{t('about.cite')}</dt><dd>{m.citation}</dd>
    <dt>{t('about.repo')}</dt><dd><a href={m.repo}>{m.repo}</a></dd>
  </dl>
{:else}
  <p class="loading">{t('load.theses')}</p>
{/if}
