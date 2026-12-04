<!--
  Profile picker. Profiles live in this browser only and have no password;
  a backup file moves them to another browser or keeps them safe.
-->
<script lang="ts">
  import { onMount } from 'svelte';
  import { app } from './state.svelte';
  import * as db from './storage';
  import Logo from './ui/Logo.svelte';
  import { download, safeName } from './io';
  import { LANGS, lang, setLang, t, tn } from './i18n.svelte';

  let users = $state<db.User[]>([]);
  let name = $state('');
  let loaded = $state(false);
  let confirm = $state<string | null>(null);
  let busy = $state(false);
  let error = $state<string | null>(null);
  let restoreInput = $state<HTMLInputElement>();
  const last = (() => {
    try { return localStorage.getItem('conceptmappr:user'); } catch { return null; }
  })();

  const initials = (n: string) => n.split(/\s+/).filter(Boolean).slice(0, 2).map((w) => w[0].toUpperCase()).join('') || '?';

  onMount(async () => {
    try {
      users = await db.listUsers();
      loaded = true;
    } catch (e) {
      error = `${db.storageError(e)} ${t('Profiles and maps cannot be saved here. Try a normal (non-private) window or another browser.')}`;
    }
  });

  async function backup(u: db.User) {
    error = null;
    try {
      const data = await db.exportProfile(u);
      download(`${safeName(u.name)}-conceptmappr-backup-${new Date().toISOString().slice(0, 10)}.json`, JSON.stringify(data), 'application/json');
      await db.markBackedUp(u);
      users = await db.listUsers();
      app.notify(tn(data.maps.length, 'Backup of {n} map downloaded', 'Backup of {n} maps downloaded'));
    } catch (e) {
      error = `${t('The backup could not be created.')} ${db.storageError(e)}`;
    }
  }

  async function restore(file: File) {
    error = null;
    try {
      const u = await db.importProfile(await file.text());
      users = await db.listUsers();
      app.notify(t('Profile restored as “{name}”', { name: u.name }));
    } catch (e) {
      const msg = (e as Error).message;
      error = (e as Error).name === 'Error' && msg ? `${file.name}: ${msg}` : `${t('The profile could not be restored.')} ${db.storageError(e)}`;
    }
  }

  async function select(u: db.User) {
    if (busy) return;
    busy = true;
    await app.login(u);
  }

  async function add(e: SubmitEvent) {
    e.preventDefault();
    if (!name.trim() || busy) return;
    const u = await db.addUser(name);
    name = '';
    await select(u);
  }

  async function remove(u: db.User) {
    try {
      await db.deleteUser(u);
    } catch (e) {
      error = `${t('The profile could not be deleted.')} ${db.storageError(e)}`;
    }
    users = await db.listUsers();
    confirm = null;
  }
</script>

<main class="login">
  <div class="lang-switch" role="radiogroup" aria-label={t('Language')}>
    {#each LANGS as [code, name] (code)}
      <button class:active={lang() === code} role="radio" aria-checked={lang() === code} onclick={() => setLang(code)}>{name}</button>
    {/each}
  </div>
  <div class="login-card">
    <span class="login-mark"><Logo size={52} /></span>
    <h1>ConceptMappR</h1>
    <p class="login-sub">{t('Draw, analyze and discuss concept maps.')}</p>

    <div class="local-note">
      <strong>{t('Everything stays in this browser')}</strong>
      <p>{t('No account, nothing uploaded: profiles and maps are stored on this device, in this browser only. They are not available in other browsers or on other computers, they disappear when you clear your browsing data, and private windows forget them when closed. Download a backup now and then to keep your maps safe. You can restore it here, in any browser.')}</p>
    </div>

    {#if error}<p class="login-error" role="alert">{error}</p>{/if}

    {#if loaded && users.length}
      <h2>{t('Choose your profile')}</h2>
      <ul class="profiles">
        {#each users as u (u.id)}
          <li class:last={u.id === last}>
            <button class="profile" disabled={busy} onclick={() => select(u)}>
              <span class="avatar" style:background={u.color}>{initials(u.name)}</span>
              <span class="profile-name">{u.name}</span>
            </button>
            {#if confirm === u.id}
              <div class="profile-confirm">
                {t('Delete {name} and all maps? This cannot be undone.', { name: u.name })}
                <button class="btn small danger-btn" onclick={() => remove(u)}>{t('Delete')}</button>
                <button class="btn small ghost-btn" onclick={() => (confirm = null)}>{t('Cancel')}</button>
              </div>
            {:else}
              <button class="profile-backup" title={t('Download a backup of {name}', { name: u.name })} aria-label={t('Download a backup of {name}', { name: u.name })} onclick={() => backup(u)}>⤓</button>
              <button class="profile-remove" title={t('Delete profile')} onclick={() => (confirm = u.id)}>✕</button>
            {/if}
          </li>
        {/each}
      </ul>
    {/if}

    {#if loaded}
      <form class="add-user" onsubmit={add}>
        <h2>{users.length ? t('Or add a new profile') : t('Create your profile')}</h2>
        <div class="row">
          <input class="field" placeholder={t('Your name')} bind:value={name} maxlength="40" />
          <button class="btn primary" type="submit" disabled={!name.trim() || busy}>{t('Continue')}</button>
        </div>
      </form>
    {/if}

    {#if loaded}
      <p class="login-note">
        <button class="link-btn" onclick={() => restoreInput?.click()}>{t('Restore a profile from a backup file…')}</button>
        <span class="login-hint">{t('A backup holds a whole profile. Single exported maps are added with Import… inside a profile.')}</span>
        <input
          bind:this={restoreInput}
          type="file"
          hidden
          accept=".json,application/json"
          onchange={(e) => { const f = e.currentTarget.files?.[0]; if (f) restore(f); e.currentTarget.value = ''; }}
        />
      </p>
    {/if}
  </div>
</main>
