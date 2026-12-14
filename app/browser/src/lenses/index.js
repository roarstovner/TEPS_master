// The list of lenses: which component shows each, and the order and label in
// the navigation. `view: true` marks a view of the selection: it is shown in
// the workspace (lib/Workspace.svelte), with the search and the filters at
// the side and a tab for each view; the others are pages of their own (the
// header links to them). To add a lens: write src/lenses/<Name>.svelte, add a
// line here, and add its id to LENSES in data/url.js (and strings in i18n.js).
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
  { id: 'list', view: true, label: 'nav.list', component: List },
  { id: 'trends', view: true, label: 'nav.trends', component: Trends },
  { id: 'map', view: true, label: 'nav.map', component: MapLens },
  { id: 'compare', view: true, label: 'nav.compare', component: Compare },
  { id: 'screening', view: true, label: 'nav.screening', component: Screening },
  { id: 'about', label: 'nav.about', component: About },
  { id: 'help', label: 'nav.help', component: Help },
]

/** The views of the selection, in tab order. */
export const VIEWS = LENS_LIST.filter((l) => l.view)
export const isView = (lens) => VIEWS.some((l) => l.id === lens)
