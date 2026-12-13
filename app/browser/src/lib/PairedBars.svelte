<!-- Two groups side by side: for every row (a year, a programme, an
     institution, a cluster) a bar for A and a bar for B, each with its
     share as text and the number of theses in parentheses, so that nothing
     is told by colour or length alone. The caption says what the shares are
     of. Used by the Compare lens. Rows: [{ key, label, title?, a: { n,
     share }, b: { n, share } }]. -->
<script>
  import { t, num } from '../data/i18n.js'

  let { rows, caption, heading, nA, nB } = $props()

  // all bars in one chart use the same scale: the largest share is full width
  const top = $derived(Math.max(0.0001, ...rows.flatMap((r) => [r.a.share ?? 0, r.b.share ?? 0])))
  const pct = (x) => (x == null ? '–' : `${x < 0.1 && x > 0 ? (Math.round(x * 1000) / 10).toLocaleString('nb-NO') : Math.round(x * 100)} %`)
  const text = (c) => t('cmp.share', { p: pct(c.share), n: num(c.n) })
</script>

<figure class="paired">
  <figcaption><strong>{heading}</strong> <span class="note">{caption}</span></figcaption>
  <table>
    <thead>
      <tr>
        <th scope="col">{heading}</th>
        <th scope="col"><i class="sw a"></i>{t('cmp.A')} (N = {num(nA)})</th>
        <th scope="col"><i class="sw b"></i>{t('cmp.B')} (N = {num(nB)})</th>
      </tr>
    </thead>
    <tbody>
      {#each rows as r (r.key)}
        <tr>
          <th scope="row" title={r.title}>{r.label}</th>
          {#each [['a', r.a], ['b', r.b]] as [side, c] (side)}
            <td>
              <span class="bar" aria-hidden="true"><i class={side} style:width="{((c.share ?? 0) / top) * 100}%"></i></span>
              <span class="val">{text(c)}</span>
            </td>
          {/each}
        </tr>
      {/each}
    </tbody>
  </table>
</figure>
