<!-- LLM feedback, running against a local / Swiss endpoint. -->
<script lang="ts">
  import { tick } from 'svelte';
  import { app, type ResolvedSuggestion } from '../state.svelte';
  import { nodeText } from '../model';
  import { setupGuideUrl, t } from '../i18n.svelte';
  import { HAS_PROXY, LLM_LOCKED, SITE_PROVIDES_LLM, describeMap, streamChat, suggest, systemPrompt, type ChatMessage } from '../llm';
  import Section from '../ui/Section.svelte';
  import Segmented from '../ui/Segmented.svelte';
  import ModelPicker from '../ModelPicker.svelte';
  import { renderMarkdown } from '../markdown';

  let messages = $state<ChatMessage[]>([]);
  let input = $state('');
  let busy = $state<false | 'chat' | 'suggest'>(false);
  let error = $state<string | null>(null);
  let useReference = $state(true);
  let abort: AbortController | null = null;
  let panel: HTMLDivElement;
  /** Follow new text unless the user scrolled up to read. */
  let stick = true;
  const onscroll = () => (stick = panel.scrollHeight - panel.scrollTop - panel.clientHeight < 60);
  // Scroll to the very bottom (below the sticky input) whenever the chat grows.
  $effect(() => {
    void messages.length;
    void messages[messages.length - 1]?.content;
    void error;
    void busy;
    tick().then(() => { if (stick && panel) panel.scrollTop = panel.scrollHeight; });
  });

  const s = $derived(app.llm);
  const system = () =>
    systemPrompt(s, describeMap(app.current!), useReference && app.refMap ? describeMap(app.refMap) : undefined);

  async function send(text: string) {
    if (!text.trim() || busy) return;
    error = null;
    const history: ChatMessage[] = [...messages, { role: 'user', content: text }];
    messages = [...history, { role: 'assistant', content: '' }];
    input = '';
    stick = true;
    busy = 'chat';
    abort = new AbortController();
    try {
      // With $state, the last message can simply be mutated in place.
      await streamChat(s, [{ role: 'system', content: system() }, ...history], (t) => {
        messages[messages.length - 1].content += t;
      }, abort.signal);
    } catch (e) {
      if ((e as Error).name !== 'AbortError') {
        error = (e as Error).message;
        if (!messages[messages.length - 1]?.content) messages = messages.slice(0, -1);
      }
    } finally {
      busy = false;
    }
  }

  async function runSuggest() {
    error = null;
    busy = 'suggest';
    try {
      const list = await suggest(s, system());
      app.applySuggestions(list);
      if (!list.length) error = t('The model returned no usable suggestions.');
    } catch (e) {
      error = (e as Error).message;
    } finally {
      busy = false;
    }
  }

  function discussSelection() {
    const label = new Map(app.concepts.map((n) => [n.id, nodeText(n.data)]));
    const node = app.selectedNodes[0];
    const edge = app.selectedEdges[0];
    if (node) {
      const props = app.links
        .filter((e) => e.source === node.id || e.target === node.id)
        .map((e) => `"${label.get(e.source)}" —[${e.data!.label || '?'}]→ "${label.get(e.target)}"`);
      send(
        `${t('Let’s discuss the concept “{label}”.', { label: nodeText(node.data) })} ${props.length ? t('Its propositions are: {props}.', { props: props.join('; ') }) : t('It is not linked yet.')} ${t('Is anything wrong, unclear or missing around this concept?')}`,
      );
    } else if (edge) {
      send(
        t('Let’s discuss the proposition “{prop}”. Is it correct, and is the linking phrase precise?', {
          prop: `${label.get(edge.source)} —[${edge.data!.label || t('no linking phrase')}]→ ${label.get(edge.target)}`,
        }),
      );
    }
  }

  const conceptRefs = $derived(app.concepts.map((n) => ({ id: n.id, label: n.data.label })));

  /** Concept names in answers are buttons: show that concept on the map. */
  function onChatClick(e: MouseEvent) {
    const id = (e.target as HTMLElement).closest<HTMLElement>('.concept-ref')?.dataset.id;
    if (id) app.focusElement(id);
  }

  const title = (x: ResolvedSuggestion) =>
    x.type === 'add_concept' ? x.label : x.type === 'add_link' ? `${x.from} → ${x.to}` : x.type === 'relabel' ? `${x.target} ⇒ ${x.new_label}` : x.target;

  const TYPE_NAMES: Record<string, string> = { add_concept: 'add concept', add_link: 'add link', relabel: 'relabel', flag: 'check' };
</script>

<div class="panel-body assistant" bind:this={panel} {onscroll}>
  <Section title={t('Model')}>
    {#snippet info()}
      <p>{t('The language model that gives feedback. It runs on a server you choose; your map is sent to it with each request, so use one on this computer or a Swiss-hosted one.')}</p>
      {#if LLM_LOCKED}
        <p>{t('This site provides the language model; it is the same for everyone using the site.')}</p>
      {:else if SITE_PROVIDES_LLM && !HAS_PROXY}
        <p>{t('This site provides a language model. Under Connection you can use another OpenAI-compatible endpoint instead.')}</p>
      {:else if HAS_PROXY}
        <p>{@html t('Under <b>Connection</b>: <code>/llm/v1</code> is forwarded by the dev server to Ollama on this computer (<code>LLM_TARGET</code>, default <code>http://localhost:11434</code>). Any OpenAI-compatible endpoint works, e.g. vLLM.')}</p>
      {:else}
        <p>{@html t('To use the assistant here, install <b>Ollama</b> on your computer, download a model (e.g. <code>ollama pull llama3.1:8b</code>) and start it so that this website may use it:')}</p>
        <p><code>OLLAMA_ORIGINS={location.origin} ollama serve</code></p>
        <p>{t('Your map then goes only to your own computer. Some browsers ask for permission to access local apps.')}</p>
        <p><a href={setupGuideUrl()} target="_blank" rel="noopener">{t('Step-by-step guide for Mac, Windows and Linux')} ↗</a></p>
      {/if}
    {/snippet}
    <ModelPicker />
  </Section>

  <Section title={t('Feedback')}>
      {#snippet info()}
        <p>{@html t('<b>Coach me</b>: the assistant points you to what to look at and asks guiding questions, without giving away the answer. Best while learning.')}</p>
        <p>{@html t('<b>Direct feedback</b>: the assistant says plainly what is missing, unclear or incorrect, and how to fix it. Best for a quick check or a final revision.')}</p>
        <p>{@html t('This applies to <i>Review map</i>, <i>Discuss selection</i> and your questions. <i>Suggest improvements</i> always proposes concrete changes that you can accept or dismiss.')}</p>
      {/snippet}
      <Segmented
        value={s.style}
        onchange={(style) => app.setLlm({ ...s, style })}
        options={[
          { value: 'socratic', label: t('Coach me'), title: t('Guiding questions instead of answers') },
          { value: 'direct', label: t('Direct feedback'), title: t('Says plainly what to fix') },
        ]}
      />
      {#if app.refMap}
        <label class="check"><input type="checkbox" bind:checked={useReference} /> {t('Use reference map “{title}”', { title: app.refMap.title })}</label>
      {/if}
      <div class="actions">
        <button class="btn" title={t('Feedback on the whole map')} disabled={!!busy} onclick={() => send(t('Please review my concept map as a whole: structure, important missing concepts or links, vague linking phrases, and anything that seems incorrect.'))}>{t('Review map')}</button>
        <button class="btn" disabled={!!busy || (!app.selectedNodes.length && !app.selectedEdges.length)} onclick={discussSelection} title={t('Talk about the selected concept or link')}>{t('Discuss selection')}</button>
        <button class="btn primary" title={t('Concrete changes, shown as dashed elements you can accept (✓) or dismiss (✕)')} disabled={!!busy} onclick={runSuggest}>{busy === 'suggest' ? t('Thinking…') : t('Suggest improvements')}</button>
      </div>
  </Section>

  {#if app.openSuggestions.length}
    <Section title={t('Suggestions')} count={app.openSuggestions.length}>
      {#snippet aside()}<button class="btn small ghost-btn" onclick={() => app.clearSuggestions()}>{t('Clear all')}</button>{/snippet}
      <ul class="suggestions">
        {#each app.openSuggestions as x (x.key)}
          {@const target = app.suggestionTarget(x)}
          <li class="sugg {x.type}" class:clickable={!!target}>
            <button class="sugg-body" disabled={!target} title={target ? t('Show on map') : t('Could not be placed on the map')} onclick={() => target && app.focusElement(target)}>
              <div class="sugg-head"><span class="tag">{t(TYPE_NAMES[x.type] ?? x.type)}</span><b>{title(x)}</b></div>
              <p>{x.rationale}</p>
            </button>
            <div class="row">
              {#if x.type === 'flag'}
                <button class="btn small ghost-btn" onclick={() => app.dismissSuggestion(x)}>{t('Got it')}</button>
              {:else if target && (x.type !== 'add_link' || x.ghostEdge)}
                <button class="btn small" onclick={() => app.acceptSuggestion(x)}>{x.type === 'relabel' ? t('Apply') : t('Add to map')}</button>
                <button class="btn small ghost-btn" onclick={() => app.dismissSuggestion(x)}>{t('Dismiss')}</button>
              {:else}
                <span class="muted">{t('Could not be placed (unknown concept).')}</span>
                <button class="btn small ghost-btn" onclick={() => app.dismissSuggestion(x)}>{t('Dismiss')}</button>
              {/if}
            </div>
          </li>
        {/each}
      </ul>
    </Section>
  {/if}

  <!-- svelte-ignore a11y_click_events_have_key_events, a11y_no_static_element_interactions -->
  <div class="chat" onclick={onChatClick}>
    {#if !messages.length && !error}
      <p class="hint">{t('Ask about your map, or use the buttons above. Your map is sent to the model with every message.')}</p>
    {/if}
    {#each messages as m, i (i)}
      {#if m.role === 'assistant' && m.content}
        <div class="msg assistant md">{@html renderMarkdown(m.content, conceptRefs)}</div>
      {:else}
        <div class="msg {m.role}">{m.content || (busy ? '…' : '')}</div>
      {/if}
    {/each}
    {#if error}<div class="msg error">{error}</div>{/if}
  </div>
  <form class="chat-input" onsubmit={(e) => { e.preventDefault(); send(input); }}>
    <textarea
      rows="2"
      placeholder={t('Ask about your map…')}
      bind:value={input}
      onkeydown={(e) => { if (e.key === 'Enter' && !e.shiftKey) { e.preventDefault(); send(input); } }}
    ></textarea>
    {#if busy === 'chat'}
      <button type="button" class="btn" onclick={() => abort?.abort()}>{t('Stop')}</button>
    {:else}
      <button type="submit" class="btn primary" disabled={!input.trim()}>{t('Send')}</button>
    {/if}
  </form>
</div>
