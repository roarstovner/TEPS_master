<!-- The download dialog (a native <dialog>, opened by `ui.download`): choose a
     format, see how many theses go in, and get one ZIP with the data and the
     files that explain it (download/bundle.js). If the abstracts are still
     loading, the download starts when they are there. -->
<script>
  import { t, num } from '../data/i18n.js'
  import { data } from '../data/data.svelte.js'
  import { app, view, ui, hrefFor } from '../data/state.svelte.js'
  import { meaning } from '../meaning/client.svelte.js'
  import { FORMATS, saveFile } from '../download/save.js'

  let dialog = $state()
  let format = $state('csv')
  let wanted = $state(false) // clicked, and waiting for the abstracts
  let busy = $state(false)
  let said = $state('')
  let failed = $state(false)

  // open and close the native dialog from `ui.download`
  $effect(() => {
    if (!dialog) return
    if (ui.download && !dialog.open) {
      said = ''
      failed = false
      dialog.showModal()
    } else if (!ui.download && dialog.open) dialog.close()
  })

  const count = $derived(view.hits.length)
  const meaningMode = $derived(app.selection.mode === 'meaning')

  /** The score or similarity of each exported thesis: the meaning search's
   *  similarity, or the word search's score (nothing without a search). */
  function scoring() {
    if (meaningMode && meaning.scores) return { name: 'similarity', of: (th) => Math.round(meaning.scores[th.row] * 10000) / 10000 }
    const r = view.result
    if (!meaningMode && app.selection.q.trim() && r) {
      const byRow = new Map()
      r.hits.forEach((row, i) => byRow.set(row, Math.round(r.scores[i] * 1000) / 1000))
      return { name: 'score', of: (th) => byRow.get(th.row) ?? null }
    }
    return { name: null, of: null }
  }

  /** Make and save the ZIP (the modules are loaded now, not before). */
  async function run() {
    busy = true
    wanted = false
    failed = false
    try {
      const { buildExport } = await import('../download/bundle.js')
      const meta = data.meta
      const name = (code) => meta.institutions.find((i) => i.code === code)?.name ?? code
      const s = scoring()
      const selection = $state.snapshot(app.selection)
      const url = new URL(hrefFor({ ...$state.snapshot(app), lens: 'list', id: null }), location.href).href
      const { name: file, bytes } = await buildExport({
        format,
        theses: view.hits,
        texts: data.texts,
        scoreOf: s.of,
        scoreName: s.name,
        ctx: { selection, url, version: meta.version, citation: meta.citation, date: new Date(), institutionName: name },
      })
      saveFile(file, bytes, 'application/zip')
      said = t('dl.done', { file })
    } catch (e) {
      failed = true
      said = t('dl.failed', { message: e.message })
    } finally {
      busy = false
    }
  }

  // clicking while the abstracts load: wait, then go
  $effect(() => {
    if (wanted && data.texts && !busy) run()
  })

  const start = () => {
    said = ''
    wanted = true
  }
</script>

<dialog bind:this={dialog} class="modal" aria-labelledby="dl-h" onclose={() => (ui.download = false)}>
  <h2 id="dl-h">{t('dl.heading')}</h2>
  <p><strong>{t('dl.count', { n: num(count) })}</strong></p>
  {#if meaningMode}<p class="note">{t('dl.meaningNote', { n: app.selection.n })}</p>{/if}
  <fieldset>
    <legend>{t('dl.format')}</legend>
    {#each FORMATS as f (f)}
      <label class="fmt">
        <input type="radio" name="dl-format" value={f} bind:group={format} />
        <span><strong>{t(`dl.f.${f}`)}</strong><br /><small>{t(`dl.f.${f}.about`)}</small></span>
      </label>
    {/each}
  </fieldset>
  <p class="note">{t('dl.zip')}</p>
  <p class="note" role="status">
    {#if wanted && !data.texts}{t('dl.waiting')}{:else if busy}{t('dl.busy')}{:else}<span class:fail={failed}>{said}</span>{/if}
  </p>
  <div class="dl-actions">
    <button type="button" class="primary" disabled={!count || busy || wanted} onclick={start}>{t('dl.go')}</button>
    <button type="button" onclick={() => (ui.download = false)}>{t('dl.close')}</button>
  </div>
</dialog>
