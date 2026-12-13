// Tests for the cluster label placement (no overlap, priority, on screen).
import { describe, it, expect } from 'vitest'
import { placeLabels } from './labels.js'

const L = (id, x, y, priority, w = 80, h = 18) => ({ id, x, y, w, h, priority })
const view = { width: 400, height: 300 }

describe('placeLabels', () => {
  it('shows all labels that do not overlap', () => {
    const got = placeLabels([L(1, 50, 50, 5), L(2, 250, 50, 3), L(3, 50, 200, 1)], view)
    expect(got.map((l) => l.id)).toEqual([1, 2, 3])
  })
  it('hides the lower priority of two overlapping labels', () => {
    const got = placeLabels([L(1, 100, 100, 2), L(2, 120, 105, 9)], view)
    expect(got.map((l) => l.id)).toEqual([2])
  })
  it('keeps a label that only touches another within the gap rule', () => {
    // boxes 80 wide: centres 90 apart leave 10 px, more than the 4 px gap
    expect(placeLabels([L(1, 100, 100, 2), L(2, 190, 100, 1)], view)).toHaveLength(2)
    // centres 82 apart leave 2 px: closer than the gap, so hidden
    expect(placeLabels([L(1, 100, 100, 2), L(2, 182, 100, 1)], view)).toHaveLength(1)
  })
  it('hides labels whose centre is off the screen', () => {
    expect(placeLabels([L(1, -10, 50, 1), L(2, 500, 50, 1), L(3, 200, 400, 1), L(4, 200, 100, 1)], view).map((l) => l.id)).toEqual([4])
  })
  it('shows more labels when zoomed in (centres further apart)', () => {
    const near = [L(1, 100, 100, 3), L(2, 130, 100, 2), L(3, 160, 100, 1)]
    const far = near.map((l) => ({ ...l, x: 20 + (l.x - 100) * 3 + 80 }))
    expect(placeLabels(near, view).length).toBeLessThan(placeLabels(far, view).length)
  })
  it('does not change its input', () => {
    const items = [L(1, 100, 100, 1), L(2, 100, 100, 2)]
    placeLabels(items, view)
    expect(items.map((l) => l.id)).toEqual([1, 2])
  })
})
