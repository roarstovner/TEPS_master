# Theses browser (app/browser)

A static web app for searching and exploring the ~7 000 master's theses in
`data/nva_masters.RDS`. Svelte 5 + Vite; it runs in the browser from files,
so it can be hosted on GitHub Pages. The brief is `../DESIGN.md`.

## Run

```sh
cd app/browser
npm install      # once; installs only into app/browser/node_modules
npm run dev      # development server
npm test         # vitest
npm run build    # static site in dist/ (relative paths: works under /TEPS_master/)
npm run preview  # serve dist/ to check the build
```

Needs Node 22.12 or later. Nothing is deployed from here.

## Where the data come from

```sh
Rscript data-raw/nva_masters.R   # harvest and classify -> data/
Rscript data-raw/browser_data.R  # data/ -> app/browser/public/data/
```

`public/data/` is committed (see DESIGN.md, "Data files"). The app reads
`meta.json` first; its `version` keys the browser cache.

## Folders

```
src/main.js, App.svelte, app.css   entry, shell (skip link, header, live region), styles
src/data/    i18n.js (all UI text), load.js (fetch, cache, parquet),
             data.svelte.js (what is loaded), state.svelte.js (selection, lens),
             url.js (state <-> URL)
src/search/  search code (naive.js is a placeholder until #44)
src/lenses/  one file per lens; index.js lists them
src/lib/     small shared components (Header, ...)
```

## Conventions

- **One state, in the URL.** The selection (`q`, `filters`, unticked word
  forms `off`, `sort`), the lens and the open thesis live in `app`
  (`state.svelte.js`). `url.js` converts them to and from the query string:
  `lens`, `id`, `q`, `sort`, `off=term:form`, and any other key is a filter
  (`inst=ntnu&inst=hvl`). A new filter needs no change in `url.js`: put a list
  of strings in `app.selection.filters.<key>`. Changing lens or opening a
  thesis adds a history entry; typing replaces. Never keep view state
  elsewhere unless it should not survive a reload.
- **All text through `t('key')`** from `data/i18n.js` (Norwegian bokmål now;
  English can be added as a second language in that file).
- **Lenses** are `src/lenses/<Name>.svelte`. Register one in
  `src/lenses/index.js` and add its id to `LENSES` in `data/url.js`. Links to
  lenses are real `<a href>`s (use `hrefFor`), with a click handler.
- **Loading:** `data.status` is meta, theses, texts, done or error.
  `data.texts` is `null` until the abstracts are loaded in the background;
  code that uses it must cope with that.
- **Tests** sit next to the code as `*.test.js` and test logic, not looks.
- **Comments:** every file starts with a comment saying what it does; short
  functions with a comment on why.
- **Accessibility:** keep the skip link, focus rings, the live region in
  `App.svelte` and 3:1 contrast in graphics (tokens in `app.css`).
