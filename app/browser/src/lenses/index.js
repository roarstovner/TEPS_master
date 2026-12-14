// The list of lenses: which component shows each, and the order and label in
// the navigation. To add a lens: write src/lenses/<Name>.svelte, add a line
// here, and add its id to LENSES in data/url.js (and strings in i18n.js).
import Front from './Front.svelte'
import List from './List.svelte'
import Trends from './Trends.svelte'
import MapLens from './Map.svelte'
import About from './About.svelte'
import Screening from './Screening.svelte'
import Compare from './Compare.svelte'
import Help from './Help.svelte'

export const LENS_LIST = [
  { id: 'front', label: 'nav.front', component: Front },
  { id: 'list', label: 'nav.list', component: List },
  { id: 'trends', label: 'nav.trends', component: Trends },
  { id: 'map', label: 'nav.map', component: MapLens },
  { id: 'compare', label: 'nav.compare', component: Compare },
  { id: 'screening', label: 'nav.screening', component: Screening },
  { id: 'about', label: 'nav.about', component: About },
  { id: 'help', label: 'nav.help', component: Help },
]
