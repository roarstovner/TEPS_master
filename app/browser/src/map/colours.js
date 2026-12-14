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
const BACKGROUND = { light: [251, 252, 251], dark: [36, 51, 47] } // --bg in app.css
const MIN_CONTRAST = 3.1 // dots are graphics: WCAG 1.4.11 asks 3:1 against the background

// relative luminance and contrast ratio (WCAG), for colours as [r, g, b] 0-255
const linear = (v) => ((v /= 255) <= 0.03928 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4)
const luminance = ([r, g, b]) => 0.2126 * linear(r) + 0.7152 * linear(g) + 0.0722 * linear(b)
export function contrast(a, b) {
  const [hi, lo] = [luminance(a), luminance(b)].sort((x, y) => y - x)
  return (hi + 0.05) / (lo + 0.05)
}

/** [r, g, b] (0-255) of an HSL colour: hue 0-360, saturation and lightness 0-100. */
export function hslToRgb(h, s, l) {
  s /= 100
  l /= 100
  const a = s * Math.min(l, 1 - l)
  const f = (n) => {
    const k = (n + h / 30) % 12
    return Math.round((l - a * Math.max(-1, Math.min(k - 3, 9 - k, 1))) * 255)
  }
  return [f(0), f(8), f(4)]
}

/** n distinct CSS colours for categories (clusters, programmes, institutions). */
export function categorical(n, dark = false) {
  const levels = LIGHTNESS[dark ? 'dark' : 'light']
  return Array.from({ length: n }, (_, i) => {
    const hue = Math.round((i * 137.508) % 360) // the golden angle spreads neighbours far apart
    const sat = i % 2 ? 62 : 72
    // yellows and greens are light by nature: darken (light theme) or
    // lighten (dark theme) until the dot has 3:1 against the background
    let l = levels[i % 3]
    const bg = BACKGROUND[dark ? 'dark' : 'light']
    while (contrast(hslToRgb(hue, sat, l), bg) < MIN_CONTRAST && l > 5 && l < 95) l += dark ? 1 : -1
    return `hsl(${hue} ${sat}% ${l}%)`
  })
}

const RAMP = {
  light: ['#9a7a00', '#4a9a38', '#12877a', '#2a6aa8', '#3a2a80'], // every stop 3:1 on the light background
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
export const fadedGrey = (dark = false) => (dark ? '#8d9893' : '#98a19c')

/** The colours of the bins for a colouring mode: 'cluster' and 'inst' and
 *  'prog' are categorical, 'year' is sequential. */
export function binColours(mode, n, dark = false) {
  return mode === 'year' ? sequential(n, dark) : categorical(n, dark)
}
