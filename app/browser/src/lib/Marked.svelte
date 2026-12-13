<!-- Text with its search hits marked: the segments from search/snippet.js
     ([{ text, hit }]) as plain text and <mark>. Never as HTML, so a title or
     an abstract cannot inject markup. Kept on one line: whitespace in the
     template would show up between the words. -->
<script>
  let { segments = [] } = $props()
</script>

{#each segments as s, i (i)}{#if s.hit}<mark>{s.text}</mark>{:else}{s.text}{/if}{/each}
