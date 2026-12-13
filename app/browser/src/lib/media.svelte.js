// Whether the screen is wide (a sidebar fits) or narrow (a phone). One
// reactive value, `media.wide`, kept up to date by a media query; the list
// uses it to choose between a sidebar and a dialog for the filters, and to
// fold the word-forms panel on phones. Call watchMedia() once from App.
export const WIDE_QUERY = '(min-width: 56rem)'

class Media {
  wide = $state(typeof matchMedia === 'undefined' ? true : matchMedia(WIDE_QUERY).matches)
}
export const media = new Media()

/** Start following the screen width; returns a stop function. */
export function watchMedia() {
  const q = matchMedia(WIDE_QUERY)
  const on = () => (media.wide = q.matches)
  on()
  q.addEventListener('change', on)
  return () => q.removeEventListener('change', on)
}
