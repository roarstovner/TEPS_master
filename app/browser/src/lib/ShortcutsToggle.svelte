<!-- The switch for the one-key keyboard shortcuts (WCAG 2.1.4: a shortcut of a
     single character must be possible to turn off). Used under the List and
     in Sjekk søket; the choice is shared and kept in localStorage. -->
<script>
  import { t } from '../data/i18n.js'
  import { ui, setShortcuts } from '../data/state.svelte.js'
</script>

<label class="shortcuts"><input type="checkbox" checked={ui.shortcuts} onchange={(e) => setShortcuts(e.currentTarget.checked)} /> {t('shortcuts.on')}</label>
