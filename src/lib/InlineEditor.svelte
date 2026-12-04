<!--
  Inline text editor for node labels and linking phrases.
  Enter = save, Shift+Enter = new line (multiline only), Esc = cancel.
-->
<script lang="ts">
  let {
    value,
    ondone,
    multiline = false,
    placeholder = '',
    style = '',
  }: {
    value: string;
    ondone: (v: string | null) => void;
    multiline?: boolean;
    placeholder?: string;
    style?: string;
  } = $props();

  // svelte-ignore state_referenced_locally
  let text = $state(value);
  let el: HTMLTextAreaElement;
  let done = false;

  function finish(v: string | null) {
    if (done) return;
    done = true;
    ondone(v);
  }

  // New nodes stay hidden until Svelte Flow has measured them, and hidden
  // elements cannot take focus — so retry for a few frames.
  $effect(() => {
    let tries = 0;
    let raf = 0;
    const tick = () => {
      el.focus();
      if (document.activeElement === el) el.select();
      else if (tries++ < 20) raf = requestAnimationFrame(tick);
    };
    tick();
    return () => cancelAnimationFrame(raf);
  });

  // Grow with the content.
  $effect(() => {
    void text;
    el.style.height = 'auto';
    el.style.height = el.scrollHeight + 'px';
  });
</script>

<textarea
  bind:this={el}
  bind:value={text}
  class="inline-editor nodrag nopan nowheel"
  rows="1"
  {placeholder}
  {style}
  onblur={() => finish(text)}
  onkeydown={(e) => {
    e.stopPropagation();
    if (e.key === 'Escape') finish(null);
    if (e.key === 'Enter' && !(multiline && e.shiftKey)) {
      e.preventDefault();
      finish(text);
    }
  }}
></textarea>
