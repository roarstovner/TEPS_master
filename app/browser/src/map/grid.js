// Fast picking of the dot under the mouse (chainlink #52): the points are
// sorted once into a grid of cells, and a lookup only looks at the few cells
// near the mouse. Pure, tested in grid.test.js.

/** Build the grid for points (xs[i], ys[i]) in the 0-1 square (values
 *  outside are clamped into the edge cells). cells x cells. */
export function buildGrid(xs, ys, cells = 64) {
  const n = xs.length
  const cellOf = (v) => Math.max(0, Math.min(cells - 1, Math.floor(v * cells)))
  const start = new Uint32Array(cells * cells + 1)
  for (let i = 0; i < n; i++) start[cellOf(ys[i]) * cells + cellOf(xs[i]) + 1]++
  for (let c = 0; c < cells * cells; c++) start[c + 1] += start[c]
  const fill = start.slice(0, cells * cells)
  const items = new Uint32Array(n)
  for (let i = 0; i < n; i++) items[fill[cellOf(ys[i]) * cells + cellOf(xs[i])]++] = i
  return { cells, start, items }
}

/** The point nearest to (mx, my) within `radius` (map units) that
 *  `accept(i)` allows, or -1. */
export function nearestPoint(grid, xs, ys, mx, my, radius, accept) {
  const { cells, start, items } = grid
  const cellOf = (v) => Math.max(0, Math.min(cells - 1, Math.floor(v * cells)))
  let best = -1
  let bestD = radius * radius
  for (let cy = cellOf(my - radius); cy <= cellOf(my + radius); cy++) {
    for (let cx = cellOf(mx - radius); cx <= cellOf(mx + radius); cx++) {
      const c = cy * cells + cx
      for (let k = start[c]; k < start[c + 1]; k++) {
        const i = items[k]
        const d = (xs[i] - mx) ** 2 + (ys[i] - my) ** 2
        if (d <= bestD && accept(i)) { best = i; bestD = d }
      }
    }
  }
  return best
}
