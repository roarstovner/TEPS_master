// Colours for the map dots (chainlink #52). The canvas cannot read the CSS
// variables of the page, so the colours are made here, for the light and the
// dark theme. Pure functions, tested in colours.test.js.
//
//  - categorical(n, dark): n colours that differ in hue AND lightness (about
//    38 clusters cannot be told apart by hue alone), cycling through three
//    lightness levels; all keep a clear contrast against the background.
//  - sequential(n, dark): n colours from early to late along a multi-hue
//    ramp (years).
//  - fadedGrey(dark): the dots outside the selection.

const LIGHTNESS = { light: [40, 54, 30], dark: [62, 74, 52] }

/** n distinct CSS colours for categories (clusters, programmes, institutions). */
export function categorical(n, dark = false) {
  const levels = LIGHTNESS[dark ? 'dark' : 'light']
  return Array.from({ length: n }, (_, i) => {
    const hue = Math.round((i * 137.508) % 360) // the golden angle spreads neighbours far apart
    return `hsl(${hue} ${i % 2 ? 62 : 72}% ${levels[i % 3]}%)`
  })
}

const RAMP = {
  light: ['#c9a500', '#5fb04a', '#1f9a8a', '#2a6aa8', '#3a2a80'],
  dark: ['#f0d040', '#8fd060', '#40c0b0', '#6fa8e8', '#a898f0'],
}

const hex = (c) => [1, 3, 5].map((i) => parseInt(c.slice(i, i + 2), 16))

/** n colours along the ramp, first = early, last = late (n = 1 gives the first). */
export function sequential(n, dark = false) {
  const stops = RAMP[dark ? 'dark' : 'light'].map(hex)
  return Array.from({ length: n }, (_, i) => {
    const pos = n === 1 ? 0 : (i / (n - 1)) * (stops.length - 1)
    const lo = Math.min(stops.length - 2, Math.floor(pos))
    const f = pos - lo
    const c = stops[lo].map((v, k) => Math.round(v + (stops[lo + 1][k] - v) * f))
    return `rgb(${c.join(' ')})`
  })
}

/** The colour of dots outside the selection (with the alpha it is drawn at). */
export const fadedGrey = (dark = false) => (dark ? '#8a8b90' : '#9a9a94')

/** The colours of the bins for a colouring mode: 'cluster' and 'inst' and
 *  'prog' are categorical, 'year' is sequential. */
export function binColours(mode, n, dark = false) {
  return mode === 'year' ? sequential(n, dark) : categorical(n, dark)
}
