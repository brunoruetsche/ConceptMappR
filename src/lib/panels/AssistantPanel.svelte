<!-- LLM feedback, running against a local / Swiss endpoint. -->
<script lang="ts">
  import { tick } from 'svelte';
  import { app, type ResolvedSuggestion } from '../state.svelte';
  import { nodeText } from '../model';
  import { describeMap, streamChat, suggest, systemPrompt, type ChatMessage } from '../llm';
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
  let end: HTMLDivElement;

  const s = $derived(app.llm);
  const system = () =>
    systemPrompt(s, describeMap(app.current!), useReference && app.refMap ? describeMap(app.refMap) : undefined);

  async function send(text: string) {
    if (!text.trim() || busy) return;
    error = null;
    const history: ChatMessage[] = [...messages, { role: 'user', content: text }];
    messages = [...history, { role: 'assistant', content: '' }];
    input = '';
    busy = 'chat';
    abort = new AbortController();
    try {
      // With $state, the last message can simply be mutated in place.
      await streamChat(s, [{ role: 'system', content: system() }, ...history], (t) => {
        messages[messages.length - 1].content += t;
        tick().then(() => end?.scrollIntoView({ block: 'end' }));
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
      if (!list.length) error = 'The model returned no usable suggestions.';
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
      send(`Let's discuss the concept "${nodeText(node.data)}". ${props.length ? `Its propositions are: ${props.join('; ')}.` : 'It is not linked yet.'} Is anything wrong, unclear or missing around this concept?`);
    } else if (edge) {
      send(`Let's discuss the proposition "${label.get(edge.source)}" —[${edge.data!.label || 'no linking phrase'}]→ "${label.get(edge.target)}". Is it correct, and is the linking phrase precise?`);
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

</script>

<div class="panel-body assistant">
  <Section title="Model">
    {#snippet info()}
      <p>The language model that gives feedback. It runs on a server you choose; your map is sent to it with each request, so use one on this computer or a Swiss-hosted one.</p>
      <p>Under <b>Connection</b>: <code>/llm/v1</code> is forwarded by the dev server to Ollama on this computer (<code>LLM_TARGET</code>, default <code>http://localhost:11434</code>). Any OpenAI-compatible endpoint works, e.g. vLLM.</p>
    {/snippet}
    <ModelPicker />
  </Section>

  <Section title="Feedback">
      {#snippet info()}
        <p><b>Coach me</b>: the assistant points you to what to look at and asks guiding questions, without giving away the answer. Best while learning.</p>
        <p><b>Direct feedback</b>: the assistant says plainly what is missing, unclear or incorrect, and how to fix it. Best for a quick check or a final revision.</p>
        <p>This applies to <i>Review map</i>, <i>Discuss selection</i> and your questions. <i>Suggest improvements</i> always proposes concrete changes that you can accept or dismiss.</p>
      {/snippet}
      <Segmented
        value={s.style}
        onchange={(style) => app.setLlm({ ...s, style })}
        options={[
          { value: 'socratic', label: 'Coach me', title: 'Guiding questions instead of answers' },
          { value: 'direct', label: 'Direct feedback', title: 'Says plainly what to fix' },
        ]}
      />
      {#if app.refMap}
        <label class="check"><input type="checkbox" bind:checked={useReference} /> Use reference map “{app.refMap.title}”</label>
      {/if}
      <div class="actions">
        <button class="btn" title="Feedback on the whole map" disabled={!!busy} onclick={() => send('Please review my concept map as a whole: structure, important missing concepts or links, vague linking phrases, and anything that seems incorrect.')}>Review map</button>
        <button class="btn" disabled={!!busy || (!app.selectedNodes.length && !app.selectedEdges.length)} onclick={discussSelection} title="Talk about the selected concept or link">Discuss selection</button>
        <button class="btn primary" title="Concrete changes, shown as dashed elements you can accept (✓) or dismiss (✕)" disabled={!!busy} onclick={runSuggest}>{busy === 'suggest' ? 'Thinking…' : 'Suggest improvements'}</button>
      </div>
  </Section>

  {#if app.openSuggestions.length}
    <Section title="Suggestions" count={app.openSuggestions.length}>
      {#snippet aside()}<button class="btn small ghost-btn" onclick={() => app.clearSuggestions()}>Clear all</button>{/snippet}
      <ul class="suggestions">
        {#each app.openSuggestions as x (x.key)}
          {@const target = app.suggestionTarget(x)}
          <li class="sugg {x.type}" class:clickable={!!target}>
            <button class="sugg-body" disabled={!target} title={target ? 'Show on map' : 'Could not be placed on the map'} onclick={() => target && app.focusElement(target)}>
              <div class="sugg-head"><span class="tag">{x.type.replace('_', ' ')}</span><b>{title(x)}</b></div>
              <p>{x.rationale}</p>
            </button>
            <div class="row">
              {#if x.type === 'flag'}
                <button class="btn small ghost-btn" onclick={() => app.dismissSuggestion(x)}>Got it</button>
              {:else if target && (x.type !== 'add_link' || x.ghostEdge)}
                <button class="btn small" onclick={() => app.acceptSuggestion(x)}>{x.type === 'relabel' ? 'Apply' : 'Add to map'}</button>
                <button class="btn small ghost-btn" onclick={() => app.dismissSuggestion(x)}>Dismiss</button>
              {:else}
                <span class="muted">Could not be placed (unknown concept).</span>
                <button class="btn small ghost-btn" onclick={() => app.dismissSuggestion(x)}>Dismiss</button>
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
      <p class="hint">Ask about your map, or use the buttons above. Your map is sent to the model with every message.</p>
    {/if}
    {#each messages as m, i (i)}
      {#if m.role === 'assistant' && m.content}
        <div class="msg assistant md">{@html renderMarkdown(m.content, conceptRefs)}</div>
      {:else}
        <div class="msg {m.role}">{m.content || (busy ? '…' : '')}</div>
      {/if}
    {/each}
    {#if error}<div class="msg error">{error}</div>{/if}
    <div bind:this={end}></div>
  </div>
  <form class="chat-input" onsubmit={(e) => { e.preventDefault(); send(input); }}>
    <textarea
      rows="2"
      placeholder="Ask about your map…"
      bind:value={input}
      onkeydown={(e) => { if (e.key === 'Enter' && !e.shiftKey) { e.preventDefault(); send(input); } }}
    ></textarea>
    {#if busy === 'chat'}
      <button type="button" class="btn" onclick={() => abort?.abort()}>Stop</button>
    {:else}
      <button type="submit" class="btn primary" disabled={!input.trim()}>Send</button>
    {/if}
  </form>
</div>
