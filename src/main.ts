import { mount } from 'svelte'
import '@fontsource-variable/plus-jakarta-sans' // bundled, no requests to font services
import './app.css'
import './themes.css'
import App from './App.svelte'
import { app as state } from './lib/state.svelte'

// Expose the state for automated browser tests (dev only).
if (import.meta.env.DEV) (window as unknown as { app: typeof state }).app = state

const app = mount(App, {
  target: document.getElementById('app')!,
})

export default app
