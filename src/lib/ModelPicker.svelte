<!-- Model selection with connection status; the endpoint can be changed under "Connection". -->
<script lang="ts">
  import { app } from './state.svelte';

  let { compact = false }: { compact?: boolean } = $props();
  let showConnection = $state(false);
  const s = $derived(app.llm);
  // Keep the configured model selectable even if the server does not list it.
  const options = $derived(app.models ? (app.models.includes(s.model) ? app.models : [s.model, ...app.models]) : [s.model]);
</script>

<div class="model-picker">
  <div class="model-row">
    <span class="status-dot {app.modelStatus}" title={app.modelStatus === 'ok' ? 'Connected' : app.modelStatus === 'checking' ? 'Checking…' : 'Not connected'}></span>
    <select class="field model-select" aria-label="Model" value={s.model} onchange={(e) => app.setLlm({ ...s, model: e.currentTarget.value })}>
      {#each options as m (m)}
        <option value={m}>{m}{app.models && !app.models.includes(m) ? ' (not installed)' : ''}</option>
      {/each}
    </select>
    <button class="btn icon-only" title="Reload model list" disabled={app.modelStatus === 'checking'} onclick={() => app.refreshModels()}>⟳</button>
    {#if !compact}
      <button class="btn" class:active={showConnection} onclick={() => (showConnection = !showConnection)}>⚙ Connection</button>
    {/if}
  </div>

  <label class="check">
    <input type="checkbox" checked={s.thinking} onchange={(e) => app.setLlm({ ...s, thinking: e.currentTarget.checked })} />
    <span>Let the model think first <span class="muted">(slower, sometimes more careful)</span></span>
  </label>

  {#if app.modelError}<p class="hint {app.modelStatus === 'error' ? 'error' : 'warn'}">{app.modelError}</p>{/if}

  {#if showConnection && !compact}
    <div class="connection">
      <label class="label" for="ep">Endpoint (OpenAI-compatible)</label>
      <input id="ep" class="field" value={s.baseUrl} onchange={(e) => app.setLlm({ ...s, baseUrl: e.currentTarget.value })} />
      <label class="label" for="key">API key (optional)</label>
      <input id="key" class="field" type="password" value={s.apiKey} onchange={(e) => app.setLlm({ ...s, apiKey: e.currentTarget.value })} />
      <p class="hint">
        <code>/llm/v1</code> is forwarded by the dev server to Ollama on this computer (<code>LLM_TARGET</code>, default
        <code>http://localhost:11434</code>). Point it to vLLM or a Swiss-hosted endpoint to keep data in Switzerland.
      </p>
    </div>
  {/if}
</div>
