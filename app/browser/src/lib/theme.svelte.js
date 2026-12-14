// The colour theme, light or dark (chainlink #64). It is data-theme on
// <html>, which app.css reads. index.html sets it before the page is drawn,
// so the page never flashes in the wrong theme; this module keeps it up to
// date and gives the canvas lenses (Map, MapThumb) `theme.dark`.
//
// Without a choice of the visitor's own the theme follows the system
// setting, also when that changes. The switch in the header
// (lib/ThemeSwitch.svelte) calls setTheme(), which keeps the choice in
// localStorage ('teps-theme'). Choosing the same as the system forgets the
// choice, so the page follows the system again.
const KEY = 'teps-theme'
const SYSTEM_DARK = '(prefers-color-scheme: dark)'

class Theme {
  dark = $state(typeof document !== 'undefined' && document.documentElement.dataset.theme === 'dark')
}
export const theme = new Theme()

function stored() {
  try {
    return localStorage.getItem(KEY)
  } catch {
    return null // storage blocked: the system decides
  }
}

function apply(dark) {
  theme.dark = dark
  document.documentElement.dataset.theme = dark ? 'dark' : 'light'
}

/** Use the light (false) or the dark (true) theme, and remember it. */
export function setTheme(dark) {
  apply(dark)
  try {
    if (dark === matchMedia(SYSTEM_DARK).matches) localStorage.removeItem(KEY)
    else localStorage.setItem(KEY, dark ? 'dark' : 'light')
  } catch {
    // storage blocked: the choice lasts until the page is closed
  }
}

/** Follow the system setting while the visitor has not chosen; returns a stop function. */
export function watchTheme() {
  const q = matchMedia(SYSTEM_DARK)
  const on = () => {
    const s = stored()
    apply(s === 'dark' || s === 'light' ? s === 'dark' : q.matches)
  }
  on()
  q.addEventListener('change', on)
  return () => q.removeEventListener('change', on)
}
