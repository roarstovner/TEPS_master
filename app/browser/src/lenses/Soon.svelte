<!-- Placeholder for a lens that is not built yet. -->
<script>
  import { t } from '../data/i18n.js'
  import { app } from '../data/state.svelte.js'
  import { LENS_LIST } from './index.js'
  const label = $derived(t(LENS_LIST.find((l) => l.id === app.lens)?.label ?? ''))
</script>

<h2>{label}</h2>
<p class="hint">{t('soon.text')}</p>
