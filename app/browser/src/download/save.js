// Small helpers for handing a file to the browser; kept apart from bundle.js
// so that the thesis page and the dialog can use them without loading the
// ZIP code.

/** The formats of a download, in the order of the dialog. */
export const FORMATS = ['csv', 'parquet', 'ris', 'bibtex', 'qda']

/** Hand a file to the browser as a download. */
export function saveFile(name, data, mime = 'application/octet-stream') {
  const url = URL.createObjectURL(new Blob([data], { type: mime }))
  const a = document.createElement('a')
  a.href = url
  a.download = name
  document.body.append(a)
  a.click()
  a.remove()
  setTimeout(() => URL.revokeObjectURL(url), 10000)
}
