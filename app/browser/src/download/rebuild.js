// rebuild.R: plain tidyverse R that rebuilds an exported selection from the
// published dataset (data/nva_masters.RDS on GitHub), using the ids in
// ider.csv. The filters are also written as a commented dplyr pipeline, for
// reading; the text search cannot be reproduced outside the browser, so the
// id list is what gives the selection exactly.

import { parseYears } from '../data/filters.js'

export const DATA_URL = 'https://github.com/roarstovner/TEPS_master/raw/main/data/nva_masters.RDS'

/** An R string literal: double quotes, backslash and quote escaped. */
const rs = (s) => `"${String(s).replace(/\\/g, '\\\\').replace(/"/g, '\\"').replace(/\r?\n/g, ' ')}"`
/** A text as a regular expression that matches it literally. */
const regexEscape = (s) => String(s).replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
const rvec = (list) => `c(${list.map(rs).join(', ')})`

/** The filters as lines of a commented dplyr pipeline (the names are those of
 *  data/nva_masters.RDS). Filters that only exist in the browser (map area,
 *  clusters) say so. */
export function filterLines(filters) {
  const out = []
  const f = filters ?? {}
  const y = parseYears(f.y)
  if (y) {
    const parts = [y[0] != null ? `year >= ${y[0]}` : null, y[1] != null ? `year <= ${y[1]}` : null].filter(Boolean)
    out.push(`filter(${parts.join(', ')})`)
  }
  if (f.inst?.length) out.push(`filter(institution %in% ${rvec(f.inst)})`)
  if (f.prog?.length) out.push(`filter(coalesce(programme, "unknown") %in% ${rvec(f.prog)})`)
  if (f.lang?.length) {
    const known = f.lang.filter((l) => l !== 'other')
    out.push(
      f.lang.includes('other')
        ? `filter(language %in% ${rvec(known)} | !language %in% c("nob", "nno", "eng"))   # other = every other language code`
        : `filter(language %in% ${rvec(known)})`,
    )
  }
  if (f.authors2?.length) out.push('filter(n_authors >= 2)')
  if (f.abstract?.length) out.push('filter(!is.na(abstract))')
  if (f.signal?.length) out.push(`filter(str_detect(evidence, ${rs(`(^|\\+)(${f.signal.join('|')})(\\+|$)`)}))   # evidence holds the signals joined with "+"`)
  if (f.sup?.length) out.push(`filter(str_detect(supervisors, ${rs(f.sup.map(regexEscape).join('|'))}))   # any of these supervisors`)
  if (f.cluster?.length) out.push(`# map clusters (${f.cluster.join(', ')}) are computed in the browser: use the id list`)
  if (f.lasso?.length) out.push('# an area drawn on the map: use the id list')
  return out
}

/**
 * The text of rebuild.R.
 * @param {object} c { selection, count, version, url, date }
 */
export function rebuildR({ selection: s, count, version, url, date }) {
  const lines = filterLines(s.filters)
  const code = lines.filter((l) => !l.startsWith('#'))
  const notes = lines.filter((l) => l.startsWith('#'))
  // masters |> filter(...) |> filter(...)   (as comments; a pipe ends its line)
  const steps = code.length ? ['masters', ...code] : ['masters   # no filters']
  const pipeline = [...steps.map((l, i) => `#   ${l}${i < steps.length - 1 ? ' |>' : ''}`), ...notes.map((l) => `#   ${l}`)].join('\n')
  const query = String(s.q).replace(/\s+/g, ' ').slice(0, 200)
  const when = date.toISOString().slice(0, 10)
  return `# rebuild.R - rebuild the selection in this download from the published dataset.
#
# The download was made ${when} from data version ${version}
# (${count} theses). Run it with its folder as the working directory:
#
#   Rscript rebuild.R                      # downloads data/nva_masters.RDS from GitHub
#   Rscript rebuild.R path/to/nva_masters.RDS   # or use a copy you already have
#
# The result is \`selection\`: one row per thesis, in the order of the download.
# It is kept in the session if you source() the file.

library(dplyr)
library(readr)
library(stringr)

data_url <- "${DATA_URL}"

# Folder of this script (so that it also works when run from elsewhere).
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
here <- if (length(script)) dirname(script[[1]]) else "."

# The ids of the download, in its order.
ids <- read_csv(file.path(here, "ider.csv"), col_types = "c", show_col_types = FALSE)$id

# The dataset: from the path given, else from GitHub.
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) {
  path <- args[[1]]
} else {
  path <- tempfile(fileext = ".RDS")
  download.file(data_url, path, mode = "wb", quiet = TRUE)
}
masters <- readRDS(path)

selection <- masters |>
  filter(id %in% ids) |>
  arrange(match(id, ids))

message(nrow(selection), " of ", length(ids), " theses found")
if (nrow(selection) != length(ids)) {
  warning("The dataset differs from the one the download was made from (data version ${version}): ",
          length(ids) - nrow(selection), " ids are missing. Use the data version in manifest.json.")
}

# ---------------------------------------------------------------------------
# The filters of the selection, for reading. Run on the whole dataset they
# give the theses that passed the filters (copy the lines, remove the #); the search text
# («${query}», ${s.mode === 'meaning' ? 'meaning search' : 'word search'}) is done by
# the browser and is only reproduced exactly by the id list above.
#
${pipeline}
# ---------------------------------------------------------------------------
# The browser's link to this selection:
# ${url}
`
}
