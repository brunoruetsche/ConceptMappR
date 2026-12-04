import { svelte } from '@sveltejs/vite-plugin-svelte'
import { defineConfig } from 'vite'

// LLM requests to /llm/* are proxied to a local OpenAI-compatible server, so
// the browser never talks to a third party. Default: Ollama on this machine.
//   LLM_TARGET=http://localhost:8000 npm run dev   # e.g. vLLM
const LLM_TARGET = process.env.LLM_TARGET ?? 'http://localhost:11434'

export default defineConfig({
  // Served from a subpath on GitHub Pages (/<repo>/); set by the deploy workflow.
  base: process.env.BASE_PATH ?? '/',
  plugins: [svelte()],
  server: {
    proxy: {
      '/llm': { target: LLM_TARGET, changeOrigin: true, rewrite: (p) => p.replace(/^\/llm/, '') },
    },
  },
})
