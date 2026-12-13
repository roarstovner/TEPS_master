// CSV text for Excel and R: UTF-8 with a byte-order mark (so that Excel reads
// æøå correctly), lines ended by CRLF, and a field quoted when it holds a
// comma, a quote or a line break (quotes inside are doubled).
// Also a reader for our own small CSV files (used by the tests).

const BOM = '﻿'

/** One field as text: null/undefined = empty, true/false = TRUE/FALSE. */
function text(v) {
  if (v == null) return ''
  if (typeof v === 'boolean') return v ? 'TRUE' : 'FALSE'
  return String(v)
}

/** A field, quoted when it has to be. */
export function csvField(v) {
  const s = text(v)
  return /[",\r\n]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s
}

/** CSV with a header line. `cols` are the column names (keys of the row
 *  objects), in the order wanted. */
export function toCsv(cols, rows) {
  const lines = [cols.map(csvField).join(',')]
  for (const r of rows) lines.push(cols.map((c) => csvField(r[c])).join(','))
  return `${BOM}${lines.join('\r\n')}\r\n`
}

/** The rows of a CSV text as objects (header in the first line). */
export function parseCsv(s) {
  s = s.replace(/^﻿/, '')
  const records = []
  let rec = []
  let f = ''
  let quoted = false
  for (let i = 0; i < s.length; i++) {
    const ch = s[i]
    if (quoted) {
      if (ch === '"' && s[i + 1] === '"') (f += '"'), i++
      else if (ch === '"') quoted = false
      else f += ch
    } else if (ch === '"') quoted = true
    else if (ch === ',') rec.push(f), (f = '')
    else if (ch === '\n' || ch === '\r') {
      if (ch === '\r' && s[i + 1] === '\n') i++
      rec.push(f), records.push(rec), (rec = []), (f = '')
    } else f += ch
  }
  if (f || rec.length) rec.push(f), records.push(rec)
  const [head, ...body] = records
  return body.map((r) => Object.fromEntries(head.map((h, j) => [h, r[j] ?? ''])))
}
