<!-- The switch between the light and the dark theme, in the header: two
     buttons, Lys and Mørk, and the one in use is pressed. The choice is kept
     in the browser (lib/theme.svelte.js). The icons are decoration; the
     words name the buttons. -->
<script>
  import { t } from '../data/i18n.js'
  import { theme, setTheme } from './theme.svelte.js'
</script>

<div class="theme-switch" role="group" aria-label={t('theme.label')}>
  <button type="button" aria-pressed={!theme.dark} onclick={() => setTheme(false)}>
    <svg viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linecap="round">
      <circle cx="8" cy="8" r="3" />
      <path d="M8 1.5v1.5M8 13v1.5M1.5 8H3M13 8h1.5M3.4 3.4l1.1 1.1M11.5 11.5l1.1 1.1M3.4 12.6l1.1-1.1M11.5 4.5l1.1-1.1" />
    </svg>
    {t('theme.light')}
  </button>
  <button type="button" aria-pressed={theme.dark} onclick={() => setTheme(true)}>
    <svg viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round">
      <path d="M13.5 9.8A5.6 5.6 0 0 1 6.2 2.5a5.6 5.6 0 1 0 7.3 7.3Z" />
    </svg>
    {t('theme.dark')}
  </button>
</div>
