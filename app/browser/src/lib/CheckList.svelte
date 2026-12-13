<!-- A group of checkboxes for one filter, each with its count among the
     search hits (counts leave out the filter's own selection, see
     data/filters.js). A value with count 0 stays visible but dimmed, so one
     can see that it exists; a ticked one is never hidden. -->
<script>
  import { t, num } from '../data/i18n.js'

  // options: [{ value, label, n, title? }]; selected: list of values
  let { legend, options, selected = [], ontoggle } = $props()
</script>

<fieldset class="checklist">
  <legend>{legend}</legend>
  {#each options as o (o.value)}
    <label class:dim={o.n === 0} title={o.title}>
      <input type="checkbox" checked={selected.includes(o.value)} onchange={() => ontoggle(o.value)} />
      <span class="lab">{o.label}</span>
      <small aria-label={o.n === 0 ? t('filter.zero') : t('filter.n', { n: num(o.n) })}>{num(o.n)}</small>
    </label>
  {/each}
</fieldset>
