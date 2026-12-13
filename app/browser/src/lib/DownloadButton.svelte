<!-- The "Last ned utvalget" button: opens the download dialog
     (lib/DownloadDialog.svelte, mounted once in App.svelte). -->
<script>
  import { t } from '../data/i18n.js'
  import { view, ui } from '../data/state.svelte.js'
</script>

<button type="button" class="dl-button" disabled={!view.hits.length} onclick={() => (ui.download = true)}>{t('dl.button')}</button>
