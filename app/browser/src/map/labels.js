// Placing the cluster words on the map without letting them overlap
// (chainlink #52). Pure, tested in labels.test.js.
//
// Each label is a box centred on the cluster's centre on the screen. The
// labels are taken in order of priority (the largest cluster first); a label
// is shown only when it overlaps none already shown and its centre is on the
// screen. Zooming in spreads the centres apart, so more labels fit: that is
// how "more labels as you zoom in" happens without any extra rule.

const overlap = (a, b, gap) =>
  Math.abs(a.x - b.x) < (a.w + b.w) / 2 + gap && Math.abs(a.y - b.y) < (a.h + b.h) / 2 + gap

/** `labels`: [{ id, x, y, w, h, priority }] (screen pixels, centre and size);
 *  `view`: { width, height }. Returns the labels to draw, best first. */
export function placeLabels(labels, view, gap = 4) {
  const order = labels
    .filter((l) => l.x >= 0 && l.x <= view.width && l.y >= 0 && l.y <= view.height)
    .sort((a, b) => b.priority - a.priority || a.id - b.id)
  const shown = []
  for (const l of order) if (!shown.some((s) => overlap(l, s, gap))) shown.push(l)
  return shown
}
