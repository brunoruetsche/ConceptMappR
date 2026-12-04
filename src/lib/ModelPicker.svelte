<!-- Model selection with connection status; the endpoint can be changed under "Connection". -->
<script lang="ts">
  import { app } from './state.svelte';
  import { setupGuideUrl, t } from './i18n.svelte';
  import { HAS_PROXY } from './llm';

  let { compact = false }: { compact?: boolean } = $props();
  let showConnection = $state(false);
  const s = $derived(app.llm);
  // Keep the configured model selectable even if the server does not list it.
  const options = $derived(app.models ? (app.models.includes(s.model) ? app.models : [s.model, ...app.models]) : [s.model]);
</script>

<div class="model-picker">
  <div class="model-row">
    <span class="status-dot {app.modelStatus}" title={app.modelStatus === 'ok' ? t('Connected') : app.modelStatus === 'checking' ? t('Checking…') : t('Not connected')}></span>
    <select class="field model-select" aria-label={t('Model')} value={s.model} onchange={(e) => app.setLlm({ ...s, model: e.currentTarget.value })}>
      {#each options as m (m)}
        <option value={m}>{m}{app.models && !app.models.includes(m) ? ` (${t('not installed')})` : ''}</option>
      {/each}
    </select>
    <button class="btn icon-only" title={t('Reload model list')} disabled={app.modelStatus === 'checking'} onclick={() => app.refreshModels()}>⟳</button>
    {#if !compact}
      <button class="btn" class:active={showConnection} onclick={() => (showConnection = !showConnection)}>⚙ {t('Connection')}</button>
    {/if}
  </div>

  <label class="check" title={t('Slower, sometimes more careful')}>
    <input type="checkbox" checked={s.thinking} onchange={(e) => app.setLlm({ ...s, thinking: e.currentTarget.checked })} />
    <span>{t('Let the model think first')}</span>
  </label>

  {#if app.modelError}
    <p class="hint {app.modelStatus === 'error' ? 'error' : 'warn'}">
      {app.modelError}
      {#if !HAS_PROXY}<a class="guide-link" href={setupGuideUrl()} target="_blank" rel="noopener">{t('Step-by-step guide')} ↗</a>{/if}
    </p>
  {/if}

  {#if showConnection && !compact}
    <div class="connection">
      <label class="label" for="ep">{t('Endpoint (OpenAI-compatible)')}</label>
      <input id="ep" class="field" value={s.baseUrl} onchange={(e) => app.setLlm({ ...s, baseUrl: e.currentTarget.value })} />
      <label class="label" for="key">{t('API key (optional)')}</label>
      <input id="key" class="field" type="password" value={s.apiKey} onchange={(e) => app.setLlm({ ...s, apiKey: e.currentTarget.value })} />
    </div>
  {/if}
</div>
