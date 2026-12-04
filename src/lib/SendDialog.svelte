<!--
  Send the open map to someone (e.g. a teacher): a link that carries the map,
  to copy or send by e-mail, or a file to attach.
-->
<script lang="ts">
  import { onMount } from 'svelte';
  import { app } from './state.svelte';
  import { encodeMap, shareLink } from './share';
  import { t } from './i18n.svelte';
  import Dialog from './ui/Dialog.svelte';

  let { onclose }: { onclose: () => void } = $props();

  let name = $state(app.user?.name ?? '');
  let link = $state('');
  let copied = $state(false);
  const map = app.current!;
  const hasImages = map.nodes.some((n) => n.data.image);

  async function update() {
    link = shareLink(await encodeMap($state.snapshot(map) as typeof map, name.trim()));
    copied = false;
  }
  onMount(update);

  // Mail programs cut very long links; then the file is the safer way.
  const long = $derived(link.length > 6000);
  const mailto = $derived(
    `mailto:?subject=${encodeURIComponent(t('Concept map “{title}”', { title: map.title }))}&body=${encodeURIComponent(
      `${t('Here is my concept map “{title}”. Open the link to add it to your ConceptMappR:', { title: map.title })}\n\n${link}\n\n${name.trim()}`,
    )}`,
  );

  async function copy() {
    await navigator.clipboard.writeText(link);
    copied = true;
  }
</script>

<Dialog title={t('Send map')} {onclose}>
  <p class="dialog-lead">{t('Send “{title}” to your teacher or someone else. The map travels inside the link: it is not stored on any server.', { title: map.title })}</p>

  <label class="label" for="send-name">{t('Your name (shown to the recipient)')}</label>
  <input id="send-name" class="field" bind:value={name} onchange={update} maxlength="60" />

  <label class="label" for="send-link">{t('Link')}</label>
  <textarea id="send-link" class="field share-link" rows="3" readonly value={link} onfocus={(e) => e.currentTarget.select()}></textarea>

  {#if long}
    <p class="hint warn">{hasImages ? t('This link is very long because of the images. If your e-mail program cuts it, attach the file instead.') : t('This link is very long. If your e-mail program cuts it, attach the file instead.')}</p>
  {/if}

  <div class="dialog-actions">
    <button class="btn primary" disabled={!link} onclick={copy}>{copied ? `✓ ${t('Copied')}` : t('Copy link')}</button>
    <a class="btn" class:disabled={!link} href={mailto}>{t('Send by e-mail…')}</a>
    <button class="btn" onclick={() => app.exportAs('json')} title={t('To attach to an e-mail or upload to a learning platform')}>{t('Download file')}</button>
  </div>
  <p class="hint">{t('The recipient opens the link, or pastes it under “+ New map → From files or links…” in the map library.')}</p>
</Dialog>
