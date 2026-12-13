// Geometry for the map lasso (chainlink #52): is a point inside a drawn
// polygon, how to shrink a hand-drawn outline to a few points, and how to
// write a polygon as a short text for the URL (`lasso=`) and read it back.
// Pure functions, tested in geometry.test.js. A polygon is a flat array
// [x0, y0, x1, y1, ...] in map coordinates (the 0-1 square of map.parquet).

/** Is (x, y) inside the polygon? Ray casting: count how many edges a ray to
 *  the right crosses; an odd number means inside. */
export function pointInPolygon(x, y, poly) {
  let inside = false
  const n = poly.length / 2
  for (let i = 0, j = n - 1; i < n; j = i++) {
    const xi = poly[2 * i], yi = poly[2 * i + 1]
    const xj = poly[2 * j], yj = poly[2 * j + 1]
    if (yi > y !== yj > y && x < ((xj - xi) * (y - yi)) / (yj - yi) + xi) inside = !inside
  }
  return inside
}

/** Distance from point p to the segment a-b. */
function segDist(px, py, ax, ay, bx, by) {
  const dx = bx - ax, dy = by - ay
  const len2 = dx * dx + dy * dy
  const t = len2 ? Math.max(0, Math.min(1, ((px - ax) * dx + (py - ay) * dy) / len2)) : 0
  return Math.hypot(px - (ax + t * dx), py - (ay + t * dy))
}

/** Douglas-Peucker on an open polyline given as a list of [x, y]. */
function rdp(pts, eps) {
  if (pts.length < 3) return pts
  const a = pts[0], b = pts[pts.length - 1]
  let worst = -1, at = 0
  for (let i = 1; i < pts.length - 1; i++) {
    const d = segDist(pts[i][0], pts[i][1], a[0], a[1], b[0], b[1])
    if (d > worst) { worst = d; at = i }
  }
  if (worst <= eps) return [a, b]
  return [...rdp(pts.slice(0, at + 1), eps).slice(0, -1), ...rdp(pts.slice(at), eps)]
}

/** Shrink a drawn outline to at most `max` points that keep its shape
 *  (the tolerance grows until it fits), so the URL stays short. */
export function simplifyPolygon(poly, max = 40) {
  let pts = []
  for (let i = 0; i < poly.length; i += 2) pts.push([poly[i], poly[i + 1]])
  let eps = 0.0005
  let out = pts
  while (out.length > max) {
    out = rdp(pts, eps)
    eps *= 1.4
  }
  return out.flat()
}

// --- text for the URL ---------------------------------------------------
// Each coordinate becomes 2 characters of a 64-letter alphabet (12 bits)
// that is safe in a URL (no escaping): 4 characters per point, so a lasso
// of 30 points is 120 characters. The range -0.5..1.5 gives a step of
// 0.0005, finer than a dot. Coordinates outside the range are clamped.
const ALPHABET = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_-'
const LO = -0.5, SPAN = 2, STEPS = 4095

const encodeCoord = (v) => {
  const q = Math.round(((Math.max(LO, Math.min(LO + SPAN, v)) - LO) / SPAN) * STEPS)
  return ALPHABET[q >> 6] + ALPHABET[q & 63]
}

/** Polygon -> text ("" for fewer than 3 points). */
export function encodeLasso(poly) {
  if (poly.length < 6) return ''
  let s = ''
  for (const v of poly) s += encodeCoord(v)
  return s
}

/** Text -> polygon (flat array), or null when the text is not a lasso
 *  (damaged, wrong length, fewer than 3 points). Never throws. */
export function decodeLasso(text) {
  if (typeof text !== 'string' || text.length < 12 || text.length % 4) return null
  const out = []
  for (let i = 0; i < text.length; i += 2) {
    const a = ALPHABET.indexOf(text[i]), b = ALPHABET.indexOf(text[i + 1])
    if (a < 0 || b < 0) return null
    out.push(LO + (((a << 6) | b) / STEPS) * SPAN)
  }
  return out
}
