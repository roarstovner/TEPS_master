<!-- One thesis (?id=). A stub: the full page comes in #46. -->
<script>
  import { data } from '../data/data.svelte.js'
  import { app, closeThesis } from '../data/state.svelte.js'
  const th = $derived(data.theses.find((x) => x.id === app.id))
</script>

<button onclick={closeThesis}>←</button>
{#if th}
  <h2>{th.title}</h2>
  <p><a href={th.url}>NVA</a></p>
{:else}
  <p class="loading">…</p>
{/if}
