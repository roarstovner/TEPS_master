<!-- (The canvas is hidden from screen readers: the link around it carries the description.)
     A small static picture of the map for the Front page: every thesis as a
     tiny dot in its cluster's colour, drawn once on a canvas. A click opens
     the Map lens. It is lazy: nothing is loaded until the picture is near
     the screen and the browser is idle, so the first paint is not slowed. -->
<script>
  import { onMount } from 'svelte'
  import { t } from '../data/i18n.js'
  import { data, ensureMap } from '../data/data.svelte.js'
  import { app, setLens, hrefFor } from '../data/state.svelte.js'
  import { categorical } from '../map/colours.js'
  import { theme } from './theme.svelte.js'

  const W = 360
  const H = 240
  let box
  let canvas = $state()
  let wanted = $state(false)

  const href = $derived(hrefFor({ ...app, lens: 'map', id: null }))

  // ask for the map data only when the picture is (nearly) visible and the browser is idle
  onMount(() => {
    const idle = window.requestIdleCallback ?? ((f) => setTimeout(f, 200))
    const io = new IntersectionObserver((entries) => {
      if (entries.some((e) => e.isIntersecting)) {
        io.disconnect()
        idle(() => (wanted = true))
      }
    }, { rootMargin: '200px' })
    io.observe(box)
    return () => io.disconnect()
  })
  $effect(() => {
    if (wanted && data.theses.length) ensureMap()
  })

  // draw when the map has arrived
  $effect(() => {
    const map = data.map
    if (!map || !canvas) return
    const dpr = Math.min(2, window.devicePixelRatio || 1)
    canvas.width = W * dpr
    canvas.height = H * dpr
    const ctx = canvas.getContext('2d')
    ctx.scale(dpr, dpr)
    const dark = theme.dark // redrawn when the theme changes
    const colours = categorical(map.clusters.length, dark)
    const colourOf = new Map(map.clusters.map((c, i) => [c.id, colours[i]]))
    const pad = 8
    const n = map.x.length
    // one path per colour keeps it quick
    const groups = new Map()
    for (let i = 0; i < n; i++) {
      if (Number.isNaN(map.x[i])) continue
      const colour = map.cluster[i] < 0 ? (dark ? '#7f8a85' : '#8f9892') : colourOf.get(map.cluster[i])
      let g = groups.get(colour)
      if (!g) groups.set(colour, (g = []))
      g.push(i)
    }
    for (const [colour, list] of groups) {
      ctx.fillStyle = colour
      ctx.globalAlpha = 0.85
      ctx.beginPath()
      for (const i of list) {
        const x = pad + map.x[i] * (W - 2 * pad)
        const y = pad + map.y[i] * (H - 2 * pad)
        ctx.moveTo(x + 1.6, y)
        ctx.arc(x, y, 1.6, 0, 6.2832)
      }
      ctx.fill()
    }
  })
</script>

<div bind:this={box} class="thumb">
  <a {href} onclick={(e) => { if (!(e.metaKey || e.ctrlKey || e.shiftKey)) { e.preventDefault(); setLens('map') } }} aria-label={t('front.map')}>
    <canvas bind:this={canvas} aria-hidden="true" style:width="{W}px" style:height="{H}px"></canvas>
  </a>
</div>
