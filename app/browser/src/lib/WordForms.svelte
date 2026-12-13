<!-- The word-forms panel under the search box: for each query term, the word
     forms it matches (search/forms.js) in groups, inflections and compounds,
     with the number of theses that contain each form. Every form has a
     checkbox, ticked by default; unticking one drops it from the search
     (it goes in the URL as off=term:form). A long group shows its 8 most
     common forms (and any unticked one) until "Vis alle" is pressed. -->
<script>
  import { t, num } from '../data/i18n.js'

  // terms: the search result's terms (rank.js); ontoggle(term key, form, on)
  let { terms = [], ontoggle } = $props()

  const SHOW = 8
  let open = $state({}) // "term key|group" -> all forms shown

  /** The forms to show in a group: all when opened, else the most common
   *  ones and the unticked ones (so an unticked form never hides). */
  function shown(id, forms) {
    if (open[id] || forms.length <= SHOW) return forms
    return forms.filter((f, i) => i < SHOW || !f.on)
  }

  function groupLabel(term, kind) {
    if (kind === 'compounds') return t('wf.compounds')
    if (kind === 'phrase') return t('wf.phrase')
    if (term.kind === 'prefix') return t('wf.prefix', { prefix: term.words[0] })
    if (term.kind === 'exact') return t('wf.exact')
    return t('wf.inflections')
  }
</script>

{#if terms.length}
  <section class="wordforms" aria-label={t('wf.heading')}>
    {#each terms as term (`${term.key}|${term.negated}`)}
      <div class="wf-term">
        <p class="wf-head">
          {#if term.negated}<span class="wf-not">{t('wf.excluded')}</span>{/if}
          <strong>{term.text}</strong>
          <span class="note">{t('wf.theses', { n: num(term.n) })}</span>
        </p>
        {#if !term.groups.some((g) => g.forms.length)}
          <p class="note">{t('wf.none')}</p>
        {/if}
        {#each term.groups as g (g.kind)}
          {#if g.forms.length}
            {@const id = `${term.key}|${term.negated}|${g.kind}`}
            <fieldset class="wf-group">
              <legend>{groupLabel(term, g.kind)} <span class="note">({num(g.forms.length)})</span></legend>
              {#each shown(id, g.forms) as f (f.form)}
                {#if g.kind === 'phrase'}
                  <span class="chip">{f.form} <small>{num(f.n)}</small></span>
                {:else}
                  <label class="chip" class:off={!f.on} title={t('wf.form', { form: f.form, n: num(f.n) })}>
                    <input type="checkbox" checked={f.on} onchange={(e) => ontoggle(term.key, f.form, e.currentTarget.checked)} />
                    {f.form} <small>{num(f.n)}</small>
                  </label>
                {/if}
              {/each}
              {#if g.forms.length > SHOW}
                <button type="button" class="linkish" aria-expanded={!!open[id]} onclick={() => (open[id] = !open[id])}>
                  {open[id] ? t('wf.fewer') : t('wf.more', { n: num(g.forms.length) })}
                </button>
              {/if}
            </fieldset>
          {/if}
        {/each}
      </div>
    {/each}
  </section>
{/if}
