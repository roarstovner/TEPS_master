// Entry point: loads the font and the styles and mounts the app.
import { mount } from 'svelte'
// Lexend (chainlink #65), served from this site, not a CDN: one variable
// file (all weights) per script; the browser fetches only the parts a page
// uses. Lexend has no italic; the browser slants it where one is asked for.
import '@fontsource-variable/lexend/wght.css'
import './app.css'
import App from './App.svelte'

mount(App, { target: document.getElementById('app') })
