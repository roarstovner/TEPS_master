<!-- Map lens (chainlink #52): every thesis as a dot on a canvas, placed by the
     meaning vectors (scripts/embed.mjs) so that theses that resemble each
     other lie near each other. The dots are coloured by cluster, programme,
     year or institution. The current selection (view.hits: search + filters)
     is drawn in colour on top, everything else faded grey; theses without an
     abstract (placed by their title only) are hollow. The words at the
     cluster centres are automatic: the most distinctive words of the cluster.

     What you can do: pan and zoom (drag, wheel, pinch, + and - buttons, the
     arrow keys); hover for the title, click to open the thesis; draw a lasso
     round an area to make it the selection (it goes in the URL as `lasso=`);
     choose clusters from the list (`cluster=`), which is also the way to use
     the map without a mouse; play the years.

     Drawing is by hand on one canvas, and all per-frame work uses arrays made
     when the selection or colouring changes (no new arrays per frame):
       map/bins.js    colour group per thesis + drawing order
       map/colours.js palettes       map/labels.js  label collisions
       map/grid.js    fast picking    map/geometry.js lasso polygon + URL text -->
<script>
  import DownloadButton from '../lib/DownloadButton.svelte'
  import { onMount } from 'svelte'
  import { t, num } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, view, setFilter, toggleFilter, openThesis } from '../data/state.svelte.js'
  import { COLOURS } from '../data/url.js'
  import { filterTheses } from '../data/filters.js'
  import { makeBins, orderPoints } from '../map/bins.js'
  import { binColours, fadedGrey } from '../map/colours.js'
  import { placeLabels } from '../map/labels.js'
  import { buildGrid, nearestPoint } from '../map/grid.js'
  import { decodeLasso, encodeLasso, simplifyPolygon } from '../map/geometry.js'
  import { meaning } from '../meaning/client.svelte.js'
  import { nearest, markerPosition } from '../meaning/rank.js'
  import ActiveFilters from '../lib/ActiveFilters.svelte'

  const map = $derived(data.map)
  const mode = $derived(app.colour)
  const meta = $derived(data.meta)

  // --- the user's settings that the page cannot tell us by itself ---
  let dark = $state(false)
  let reduce = $state(false) // prefers-reduced-motion: no easing, no autoplay
  let theme = { bg: '#fff', fg: '#000', accent: '#1f5fa8' } // read from the CSS at draw time
  function readTheme() {
    const cs = getComputedStyle(document.documentElement)
    theme = { bg: cs.getPropertyValue('--bg').trim() || '#fff', fg: cs.getPropertyValue('--fg').trim() || '#000', accent: cs.getPropertyValue('--accent').trim() || '#1f5fa8' }
  }

  // --- meaning search: "Din tekst" -------------------------------------
  // The searched text is marked at the weighted mean position of its 5 most
  // similar theses that have an abstract (theses placed by title only are
  // left out, as when the map itself is made), whatever the filters say.
  const MARKER_NEIGHBOURS = 5
  const marker = $derived.by(() => {
    if (app.selection.mode !== 'meaning' || !meaning.scores || !map) return null
    const allowed = Uint8Array.from(map.cluster, (c) => (c >= 0 ? 1 : 0))
    return markerPosition(nearest(meaning.scores, MARKER_NEIGHBOURS, allowed), map.x, map.y)
  })

  // --- colour groups ---------------------------------------------------
  const bins = $derived.by(() => {
    if (!map || !meta) return null
    return makeBins(mode, data.theses, {
      clusters: map.clusters,
      programmes: meta.programmes.map((p) => p.code),
      institutions: meta.institutions,
      years: meta.years,
      unknownLabel: t('programme.unknown'),
    })
  })
  const colours = $derived(bins ? binColours(mode, bins.entries.length, dark) : [])
  const clusterColour = $derived.by(() => {
    // cluster id -> colour (the colour list is by cluster only in the cluster mode)
    const m = new Map()
    if (map && mode === 'cluster') map.clusters.forEach((c, i) => m.set(c.id, colours[i]))
    return m
  })

  // --- arrays for drawing, made when the data, selection or colouring change ---
  let selected = new Uint8Array(0) // 1 = in the selection
  let visible = new Uint8Array(0) // 0 = hidden by "Spill av årene"
  let order = new Uint32Array(0)
  let start = new Uint32Array(0)
  let grid = null
  let clusterSel = new Map() // cluster id -> how many of the selection
  let binSel = $state.raw([]) // per legend entry: how many of the selection

  // "Spill av årene": show theses up to and including `year`
  const play = $state({ on: false, running: false, year: 2026 })

  $effect(() => {
    if (!map) return
    const n = data.theses.length
    selected = new Uint8Array(n)
    visible = new Uint8Array(n).fill(1)
    order = new Uint32Array(n)
    grid = buildGrid(map.x, map.y)
    fit()
    kick()
  })

  $effect(() => {
    if (!map || !bins) return
    const hits = view.hits
    const upTo = play.on ? play.year : Infinity
    selected.fill(0)
    for (const th of hits) selected[th.row] = 1
    for (let i = 0; i < visible.length; i++) visible[i] = data.theses[i].year <= upTo ? 1 : 0
    const nb = bins.entries.length
    if (start.length !== nb + 4) start = new Uint32Array(nb + 4)
    orderPoints({ bin: bins.bin, selected, visible }, nb, order, start)
    const counts = new Array(nb).fill(0)
    clusterSel = new Map()
    for (const th of hits) {
      if (!visible[th.row]) continue
      if (bins.bin[th.row] >= 0) counts[bins.bin[th.row]]++
      clusterSel.set(th.cluster, (clusterSel.get(th.cluster) ?? 0) + 1)
    }
    binSel = counts
    kick()
  })

  // a new marker: centre the map on it, zoomed in a little
  $effect(() => {
    if (!marker || !W) return kick() // (no marker: redraw without it)
    target.cx = marker[0]
    target.cy = marker[1]
    target.k = Math.max(target.k, fitK * 3)
    atFit = false
    kick()
  })

  // the hits of the search and filters EXCEPT the cluster filter: the cluster
  // list shows how many each cluster would give, also while one is chosen
  const listHits = $derived.by(() => {
    const { cluster, ...rest } = app.selection.filters
    return map ? filterTheses(view.ranked, rest) : []
  })
  const clusterRows = $derived.by(() => {
    if (!map) return []
    const sel = new Map()
    for (const th of listHits) sel.set(th.cluster, (sel.get(th.cluster) ?? 0) + 1)
    const rows = map.clusters.map((c) => ({ id: c.id, words: c.words, size: c.size, sel: sel.get(c.id) ?? 0 }))
    rows.sort((a, b) => b.size - a.size)
    const noAbs = data.theses.filter((th) => th.cluster === -1).length
    if (noAbs) rows.push({ id: -1, words: null, size: noAbs, sel: sel.get(-1) ?? 0 })
    return rows
  })
  const chosen = $derived(new Set(app.selection.filters.cluster ?? []))
  const clusterName = (r) => (r.words ? r.words.slice(0, 4).join(', ') : t('map.noAbstract'))

  // --- canvas, size and camera ---
  let canvas = $state()
  let stage = $state()
  let ctx = null
  let W = 600, H = 480, dpr = 1 // the canvas size in CSS pixels (not reactive: used per frame)
  let boxW = $state(600), boxH = $state(480) // the same, for the page (tooltip position)
  // the camera: the map point (cx, cy) in the middle of the canvas, k pixels per map unit
  const cam = { cx: 0.5, cy: 0.5, k: 400 }
  const target = { cx: 0.5, cy: 0.5, k: 400 }
  let fitK = 400
  let minK = 300, maxK = 30000
  let atFit = true

  const PAD = 1.03 // a little air (3 %) around the dots' bounding box

  /** Zoom and centre so that the bounding box of all the dots just fills the
   *  canvas (the box is 0.79 x 1 of the map, so a wide canvas keeps side margins). */
  function fit() {
    if (!map || !W) return
    let x0 = Infinity, x1 = -Infinity, y0 = Infinity, y1 = -Infinity
    for (let i = 0; i < map.x.length; i++) {
      const x = map.x[i], y = map.y[i]
      if (x < x0) x0 = x
      if (x > x1) x1 = x
      if (y < y0) y0 = y
      if (y > y1) y1 = y
    }
    if (!(x1 > x0)) return
    fitK = Math.min(W / ((x1 - x0) * PAD), H / ((y1 - y0) * PAD))
    minK = fitK * 0.8
    maxK = fitK * 80
    target.cx = (x0 + x1) / 2
    target.cy = (y0 + y1) / 2
    target.k = fitK
    Object.assign(cam, target)
    atFit = true
  }

  function resize() {
    if (!stage || !canvas) return
    const r = stage.getBoundingClientRect()
    W = Math.max(200, Math.round(r.width))
    H = Math.max(200, Math.round(r.height))
    boxW = W
    boxH = H
    dpr = window.devicePixelRatio || 1
    canvas.width = Math.round(W * dpr)
    canvas.height = Math.round(H * dpr)
    ctx = canvas.getContext('2d')
    if (atFit) fit()
    else kick()
  }

  let raf = 0
  /** Ask for a redraw on the next frame. */
  function kick() {
    if (!raf) raf = requestAnimationFrame(frame)
  }

  /** One frame: ease the camera towards its target, then draw. */
  function frame() {
    raf = 0
    const a = reduce ? 1 : 0.28
    cam.cx += (target.cx - cam.cx) * a
    cam.cy += (target.cy - cam.cy) * a
    cam.k *= Math.pow(target.k / cam.k, a)
    const moving = Math.abs(target.cx - cam.cx) * cam.k > 0.2 || Math.abs(target.cy - cam.cy) * cam.k > 0.2 || Math.abs(Math.log(target.k / cam.k)) > 0.003
    if (!moving) Object.assign(cam, target)
    draw()
    if (moving) kick()
  }

  // --- zoom and pan ---
  const clamp = (v, lo, hi) => Math.max(lo, Math.min(hi, v))
  const toMapX = (sx, c = cam) => (sx - W / 2) / c.k + c.cx
  const toMapY = (sy, c = cam) => (sy - H / 2) / c.k + c.cy

  /** Zoom by factor f keeping the map point under screen (sx, sy) still. */
  function zoomAt(f, sx = W / 2, sy = H / 2) {
    const nk = clamp(target.k * f, minK, maxK)
    const mx = toMapX(sx, target), my = toMapY(sy, target)
    target.k = nk
    target.cx = mx - (sx - W / 2) / nk
    target.cy = my - (sy - H / 2) / nk
    atFit = false
    kick()
  }
  function panBy(dx, dy) {
    target.cx -= dx / target.k
    target.cy -= dy / target.k
    atFit = false
    kick()
  }
  function resetView() {
    fit()
    kick()
  }

  // --- drawing ---
  const TAU = Math.PI * 2
  const pointRadius = () => clamp(1.7 * Math.sqrt(cam.k / fitK), 1.6, 5.5)
  const textWidth = new Map()
  let lassoNow = null // the lasso in the URL, as a polygon
  let draft = null // the lasso being drawn: flat map coordinates

  function draw() {
    if (!ctx || !map || !bins) return
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0)
    ctx.clearRect(0, 0, W, H)
    const k = cam.k
    const ox = W / 2 - cam.cx * k, oy = H / 2 - cam.cy * k
    const r = pointRadius()
    const xs = map.x, ys = map.y
    const nb = bins.entries.length
    const grey = fadedGrey(dark)
    const groups = nb + 3
    ctx.lineWidth = 1
    for (let g = 0; g < groups; g++) {
      const a = start[g], b = start[g + 1]
      if (a === b) continue
      const hollow = g === 1 || g === groups - 1
      if (g === 0) { ctx.fillStyle = grey; ctx.globalAlpha = 0.3 }
      else if (g === 1) { ctx.strokeStyle = grey; ctx.globalAlpha = 0.35 }
      else if (hollow) { ctx.strokeStyle = grey; ctx.globalAlpha = 1 }
      else { ctx.fillStyle = colours[g - 2]; ctx.globalAlpha = 0.88 }
      ctx.beginPath()
      for (let j = a; j < b; j++) {
        const i = order[j]
        const sx = xs[i] * k + ox, sy = ys[i] * k + oy
        if (sx < -r || sx > W + r || sy < -r || sy > H + r) continue
        ctx.moveTo(sx + r, sy)
        ctx.arc(sx, sy, r, 0, TAU)
      }
      if (hollow) ctx.stroke()
      else ctx.fill()
    }
    ctx.globalAlpha = 1
    drawLabels(ox, oy, k)
    drawLasso(lassoNow, ox, oy, k, false)
    if (draft) drawLasso(draft, ox, oy, k, true)
    if (marker) drawMarker(marker[0] * k + ox, marker[1] * k + oy)
  }

  /** "Din tekst": a ring with a cross and a label, on top of everything. */
  function drawMarker(sx, sy) {
    ctx.lineJoin = 'round'
    // a light halo under a dark line, so that it shows on every colour
    for (const [colour, width] of [[theme.bg, 5], [theme.fg, 2]]) {
      ctx.strokeStyle = colour
      ctx.lineWidth = width
      ctx.beginPath()
      ctx.arc(sx, sy, 10, 0, TAU)
      ctx.moveTo(sx - 15, sy)
      ctx.lineTo(sx + 15, sy)
      ctx.moveTo(sx, sy - 15)
      ctx.lineTo(sx, sy + 15)
      ctx.stroke()
    }
    ctx.font = '700 14px system-ui, sans-serif'
    ctx.textAlign = 'center'
    ctx.textBaseline = 'bottom'
    ctx.lineWidth = 4
    ctx.strokeStyle = theme.bg
    ctx.strokeText(t('map.you'), sx, sy - 17)
    ctx.fillStyle = theme.fg
    ctx.fillText(t('map.you'), sx, sy - 17)
  }

  /** The cluster words, as many as fit without overlapping, the largest
   *  clusters first. Two words when zoomed out, three when zoomed in. */
  function drawLabels(ox, oy, k) {
    const nWords = k / fitK > 2.5 ? 3 : 2
    ctx.font = '600 13px system-ui, sans-serif'
    ctx.textAlign = 'center'
    ctx.textBaseline = 'middle'
    const items = []
    for (const c of map.clusters) {
      const text = c.words.slice(0, nWords).join(' ')
      let w = textWidth.get(text)
      if (w === undefined) textWidth.set(text, (w = ctx.measureText(text).width))
      const x = c.x * k + ox, y = c.y * k + oy
      if (x < 0 || x > W || y < 0 || y > H) continue // its centre is off the screen
      // keep the whole word inside the canvas (a label near the edge is moved in)
      items.push({ id: c.id, text, x: clamp(x, (w + 6) / 2, W - (w + 6) / 2), y, w: w + 6, h: 18, priority: c.size })
    }
    const narrowed = view.hits.length < data.theses.length
    ctx.lineJoin = 'round'
    ctx.lineWidth = 4
    for (const l of placeLabels(items, { width: W, height: H })) {
      ctx.globalAlpha = narrowed && !clusterSel.get(l.id) ? 0.4 : 1
      ctx.strokeStyle = theme.bg
      ctx.strokeText(l.text, l.x, l.y)
      ctx.fillStyle = theme.fg
      ctx.fillText(l.text, l.x, l.y)
    }
    ctx.globalAlpha = 1
  }

  /** The outline of a lasso: solid for the one in use, dashed while drawing. */
  function drawLasso(poly, ox, oy, k, drawing) {
    if (!poly || poly.length < 4) return
    ctx.beginPath()
    for (let i = 0; i < poly.length; i += 2) {
      const sx = poly[i] * k + ox, sy = poly[i + 1] * k + oy
      if (i) ctx.lineTo(sx, sy)
      else ctx.moveTo(sx, sy)
    }
    if (!drawing) ctx.closePath()
    ctx.strokeStyle = theme.accent
    ctx.lineWidth = 2.5
    ctx.setLineDash(drawing ? [6, 5] : [])
    ctx.stroke()
    ctx.setLineDash([])
    if (!drawing) {
      ctx.globalAlpha = 0.08
      ctx.fillStyle = theme.accent
      ctx.fill()
      ctx.globalAlpha = 1
    }
    ctx.lineWidth = 1
  }

  $effect(() => {
    lassoNow = decodeLasso(app.selection.filters.lasso?.[0])
    void dark
    void colours
    readTheme()
    kick()
  })

  // --- pointer: pan, pinch, hover, click, lasso ---
  const ptrs = new Map() // pointer id -> { x, y } on the canvas
  let press = null // the one-finger press: { x, y, moved, touch }
  let pinch = null // two fingers: { dist }
  let lassoMode = $state(false)
  let hover = $state(null) // { i, x, y, pinned }

  const local = (e) => {
    const r = canvas.getBoundingClientRect()
    return { x: e.clientX - r.left, y: e.clientY - r.top }
  }

  /** The selected, visible dot near a screen position, or -1. */
  function pick(sx, sy) {
    if (!grid) return -1
    const radius = (pointRadius() + 5) / cam.k
    return nearestPoint(grid, map.x, map.y, toMapX(sx), toMapY(sy), radius, (i) => selected[i] === 1 && visible[i] === 1)
  }

  function onDown(e) {
    canvas.setPointerCapture(e.pointerId)
    const p = local(e)
    ptrs.set(e.pointerId, p)
    hover = null
    if (ptrs.size === 2) {
      const [a, b] = [...ptrs.values()]
      pinch = { dist: Math.hypot(a.x - b.x, a.y - b.y) }
      if (press) press.moved = true
      draft = null
    } else if (lassoMode) {
      draft = [toMapX(p.x), toMapY(p.y)]
      press = { ...p, moved: true }
    } else {
      press = { ...p, moved: false, touch: e.pointerType !== 'mouse' }
    }
  }

  function onMove(e) {
    const p = local(e)
    const prev = ptrs.get(e.pointerId)
    if (!prev) {
      if (e.pointerType === 'mouse' && !lassoMode) hoverAt(p)
      return
    }
    ptrs.set(e.pointerId, p)
    if (ptrs.size === 2 && pinch) {
      // pinch: zoom by the change of distance, pan by the movement of the middle
      const [a, b] = [...ptrs.values()]
      const dist = Math.hypot(a.x - b.x, a.y - b.y)
      const mid = { x: (a.x + b.x) / 2, y: (a.y + b.y) / 2 }
      const prevMid = { x: mid.x - (p.x - prev.x) / 2, y: mid.y - (p.y - prev.y) / 2 }
      panBy(mid.x - prevMid.x, mid.y - prevMid.y)
      if (pinch.dist > 0) zoomAt(dist / pinch.dist, mid.x, mid.y)
      pinch.dist = dist
      Object.assign(cam, target)
      return
    }
    if (draft) {
      const x = toMapX(p.x), y = toMapY(p.y)
      const n = draft.length
      if (Math.hypot(x - draft[n - 2], y - draft[n - 1]) * cam.k > 3) draft.push(x, y)
      kick()
    } else if (press) {
      if (!press.moved && Math.hypot(p.x - press.x, p.y - press.y) > 5) press.moved = true
      if (press.moved) {
        panBy(p.x - prev.x, p.y - prev.y)
        Object.assign(cam, target) // dragging follows the finger at once
        kick()
      }
    }
  }

  function onUp(e) {
    const p = local(e)
    const known = ptrs.delete(e.pointerId)
    if (!known) return
    if (ptrs.size < 2) pinch = null
    if (draft) {
      finishLasso()
    } else if (press && !press.moved && ptrs.size === 0) {
      clickAt(p, press.touch)
    }
    if (ptrs.size === 0) press = null
  }

  function onCancel(e) {
    ptrs.delete(e.pointerId)
    pinch = null
    draft = null
    press = null
    kick()
  }

  function hoverAt(p) {
    const i = pick(p.x, p.y)
    if (i < 0) hover = null
    else if (!hover || hover.i !== i) hover = { i, x: p.x, y: p.y, pinned: false }
  }

  /** A click opens the thesis; a tap on a touch screen first shows the title
   *  with a button to open it (there is no hover on a phone). */
  function clickAt(p, touch) {
    const i = pick(p.x, p.y)
    if (i < 0) {
      hover = null
      return
    }
    if (touch) hover = { i, x: p.x, y: p.y, pinned: true }
    else openThesis(data.theses[i].id)
  }

  function finishLasso() {
    const poly = draft
    draft = null
    lassoMode = false
    if (poly && poly.length >= 6) {
      const code = encodeLasso(simplifyPolygon(poly, 40))
      if (code) setFilter('lasso', [code])
    }
    kick()
  }

  function onWheel(e) {
    e.preventDefault()
    const p = local(e)
    zoomAt(Math.exp(-e.deltaY * (e.deltaMode === 1 ? 0.05 : 0.0015)), p.x, p.y)
  }

  function onKey(e) {
    if (e.key === 'Escape' && (lassoMode || draft)) {
      lassoMode = false
      draft = null
      kick()
      return
    }
    if (e.target !== stage) return
    const step = Math.min(W, H) * 0.15
    const moves = { ArrowLeft: [step, 0], ArrowRight: [-step, 0], ArrowUp: [0, step], ArrowDown: [0, -step] }
    if (moves[e.key]) panBy(...moves[e.key])
    else if (e.key === '+' || e.key === '=') zoomAt(1.5)
    else if (e.key === '-') zoomAt(1 / 1.5)
    else if (e.key === '0') resetView()
    else return
    e.preventDefault()
  }

  const tipThesis = $derived(hover ? data.theses[hover.i] : null)
  const instLabel = (code) => meta?.institutions.find((i) => i.code === code)?.label ?? code

  // --- play the years ---
  const years = $derived(meta?.years ?? [2022, 2026])
  function startPlay() {
    if (!play.on || play.year >= years[1]) play.year = years[0]
    play.on = true
    play.running = !reduce
  }
  function stopPlay() {
    play.on = false
    play.running = false
  }
  $effect(() => {
    if (!play.running) return
    const id = setInterval(() => {
      if (play.year >= years[1]) play.running = false
      else play.year++
    }, 1000)
    return () => clearInterval(id)
  })
  const playCount = $derived(play.on ? view.hits.filter((th) => th.year <= play.year).length : 0)

  // --- legend for the colourings other than cluster ---
  const legendRows = $derived(bins && mode !== 'cluster' ? bins.entries.map((e, i) => ({ key: e.key, label: e.label, colour: colours[i], n: binSel[i] ?? 0 })) : [])

  onMount(() => {
    const dq = matchMedia('(prefers-color-scheme: dark)')
    const rq = matchMedia('(prefers-reduced-motion: reduce)')
    dark = dq.matches
    reduce = rq.matches
    const onDark = () => (dark = dq.matches)
    const onReduce = () => (reduce = rq.matches)
    dq.addEventListener('change', onDark)
    rq.addEventListener('change', onReduce)
    const ro = new ResizeObserver(resize)
    ro.observe(stage)
    resize()
    stage.addEventListener('wheel', onWheel, { passive: false })
    addEventListener('keydown', onKey)
    play.year = years[1]
    return () => {
      dq.removeEventListener('change', onDark)
      rq.removeEventListener('change', onReduce)
      ro.disconnect()
      stage.removeEventListener('wheel', onWheel)
      removeEventListener('keydown', onKey)
      if (raf) cancelAnimationFrame(raf)
      play.running = false
    }
  })
</script>

<h2>{t('map.heading')}</h2>
{#if data.mapError}
  <p class="fail">{t('map.error', { message: data.mapError })}</p>
{:else if !map}
  <p class="loading">{data.theses.length ? t('map.loading') : t('load.theses')}</p>
{/if}

<div class="map-lens" hidden={!map}>
  <p class="hint">{t('map.intro')}{#if marker}{' '}{t('map.youNote')}{/if}</p>
  <ActiveFilters />
  <p class="map-counts"><strong>{app.selection.mode === 'meaning' ? view.counts : t('map.counts', { n: num(view.hits.length), total: num(data.theses.length) })}</strong>{#if play.on}<span>&nbsp;· {t('map.playCount', { year: play.year, n: num(playCount), total: num(data.theses.length) })}</span>{/if}</p>

  <p class="dl-row"><DownloadButton /></p>
  <div class="map-controls">
    <div role="group" aria-label={t('map.colour')} class="seg">
      <span class="note">{t('map.colour')}</span>
      {#each COLOURS as c (c)}
        <button type="button" aria-pressed={mode === c} onclick={() => (app.colour = c)}>{t(`map.colour.${c}`)}</button>
      {/each}
    </div>
    <div class="seg">
      <button type="button" onclick={() => zoomAt(1.6)} aria-label={t('map.zoomIn')}>+</button>
      <button type="button" onclick={() => zoomAt(1 / 1.6)} aria-label={t('map.zoomOut')}>−</button>
      <button type="button" onclick={resetView}>{t('map.reset')}</button>
      <button type="button" class="toggle" aria-pressed={lassoMode} onclick={() => (lassoMode = !lassoMode)}>{t('map.lasso')}</button>
      {#if app.selection.filters.lasso?.length}
        <button type="button" onclick={() => setFilter('lasso', [])}>{t('map.lassoRemove')}</button>
      {/if}
      {#if play.on}
        <button type="button" onclick={stopPlay}>{t('map.stopPlay')}</button>
      {:else}
        <button type="button" onclick={startPlay}>{t('map.play')}</button>
      {/if}
    </div>
  </div>
  {#if lassoMode}<p class="note" role="status">{t('map.lassoHelp')}</p>{/if}

  {#if play.on}
    <div class="map-play">
      {#if !reduce}
        <button type="button" onclick={() => (play.running = !play.running)}>{play.running ? t('map.pause') : t('map.play')}</button>
      {/if}
      <button type="button" onclick={() => (play.year = Math.max(years[0], play.year - 1))} aria-label={t('map.prevYear')} disabled={play.year <= years[0]}>‹</button>
      <input type="range" min={years[0]} max={years[1]} step="1" bind:value={play.year} aria-label={t('map.yearSlider')} aria-valuetext={t('map.year', { year: play.year })} />
      <button type="button" onclick={() => (play.year = Math.min(years[1], play.year + 1))} aria-label={t('map.nextYear')} disabled={play.year >= years[1]}>›</button>
      <strong>{t('map.year', { year: play.year })}</strong>
    </div>
  {/if}

  <div class="map-layout">
    <div class="map-main">
      <!-- svelte-ignore a11y_no_noninteractive_tabindex -->
      <div class="map-stage" class:lasso={lassoMode} bind:this={stage} tabindex="0" role="group" aria-label={t('map.canvas', { n: num(data.theses.length) })}>
        <canvas
          bind:this={canvas}
          aria-hidden="true"
          onpointerdown={onDown}
          onpointermove={onMove}
          onpointerup={onUp}
          onpointercancel={onCancel}
          onpointerleave={() => { if (hover && !hover.pinned) hover = null }}
        ></canvas>
        {#if tipThesis}
          <div class="map-tip" class:pinned={hover.pinned} style="left: {Math.min(hover.x + 12, boxW - 240)}px; top: {Math.min(hover.y + 14, boxH - 70)}px">
            <strong>{tipThesis.title}</strong>
            <div>{t('map.tip', { inst: instLabel(tipThesis.institution), year: tipThesis.year })}</div>
            {#if hover.pinned}<button type="button" onclick={() => openThesis(tipThesis.id)}>{t('map.open')}</button>{/if}
          </div>
        {/if}
      </div>
      <p class="note">{t('map.note')}</p>
    </div>

    <div class="map-side">
      {#if mode !== 'cluster' && bins}
        <section aria-label={t('map.legend')}>
          <h3>{t('map.legend')}</h3>
          {#if mode === 'year'}
            <p class="note">{t('map.legendYears', { from: years[0], to: years[1] })}</p>
          {/if}
          <ul class="legend map-legend">
            {#each legendRows as r (r.key)}
              <li><i style="background: {r.colour}"></i>{r.label} <small>({t('map.inSel', { n: num(r.n) })})</small></li>
            {/each}
          </ul>
        </section>
      {/if}
      <section aria-label={t('map.clusters')}>
        <h3>{t('map.clusters')}</h3>
        <p class="note">{t('map.clustersHelp')}
          {#if chosen.size}<button type="button" class="linkish" onclick={() => setFilter('cluster', [])}>{t('map.clusterClear')}</button>{/if}
        </p>
        <ul class="cluster-list">
          {#each clusterRows as r (r.id)}
            <li>
              <button type="button" aria-pressed={chosen.has(String(r.id))} aria-label={r.words ? t('map.clusterRow', { words: clusterName(r), size: r.size, sel: r.sel }) : `${clusterName(r)}, ${r.size}, ${t('map.inSel', { n: r.sel })}`} onclick={() => toggleFilter('cluster', String(r.id))}>
                {#if mode === 'cluster'}
                  {#if r.id >= 0}<i style="background: {clusterColour.get(r.id)}"></i>{:else}<i class="hollow"></i>{/if}
                {/if}
                <span class="cwords">{clusterName(r)}</span>
                <small>{num(r.sel)} / {num(r.size)}</small>
              </button>
            </li>
          {/each}
        </ul>
      </section>
    </div>
  </div>
</div>
