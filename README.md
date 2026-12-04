# ConceptMappR

A web app to draw, analyze and compare concept maps, built with Svelte 5 and Svelte Flow. It runs entirely in the browser. There are no accounts and no database: profiles and maps are stored in the browser (IndexedDB), and the optional assistant only talks to an LLM server you run yourself.

The original R Shiny app is in [`legacy/shiny-app/`](legacy/shiny-app/) for reference.

## Run

```bash
npm install
npm run dev          # http://localhost:5173
npm test             # analysis/matching/import tests (reference values from igraph)
npm run check        # type checking (svelte-check)
npm run build        # static files in dist/, servable by any web server
```

On the first start you create a profile. Each new profile starts with one empty map.

### Deploy (GitHub Pages)

Every push to `v2` runs the tests, builds the app and publishes it on GitHub Pages (`.github/workflows/pages.yml`). One-time setup on github.com: **Settings → Pages → Source: GitHub Actions**; while `v2` is not the default branch, also allow it under **Settings → Environments → github-pages → Deployment branches**. The app is then at `https://<user>.github.io/<repo>/`.

On GitHub Pages only the app's files are hosted: maps stay in each visitor's browser. There is no `/llm` forwarding there, so the published app talks to [Ollama](https://ollama.com) on the visitor's own computer (`http://localhost:11434`). Ollama must allow the site's address:

```bash
ollama pull llama3.1:8b
OLLAMA_ORIGINS=https://brunoruetsche.github.io ollama serve
# with the Ollama Mac app instead: launchctl setenv OLLAMA_ORIGINS https://brunoruetsche.github.io, then restart the app
```

Without it, the assistant and LLM matching show how to set this up; everything else works.

### Languages

English and German (profile screen and profile menu). Texts go through `t()` in `src/lib/i18n.svelte.ts`, with the English text as key; translations are in `src/lib/i18n/de.ts`. `npm test` fails when a text has no German translation.

### Assistant and LLM matching (optional, local LLM)

Requests to `/llm/*` are proxied by the dev server to an OpenAI-compatible server, by default [Ollama](https://ollama.com) on `http://localhost:11434`:

```bash
ollama pull llama3.1:8b              # or an Apertus build, qwen2.5, mistral, …
npm run dev
# other server, e.g. vLLM:
LLM_TARGET=http://localhost:8000 npm run dev
```

The model name, endpoint and API key can be changed under **Assistant → Connection**.

## Where data is stored

Everything stays in the browser of the device it was created on. Profiles and maps are not available in other browsers or on other computers. They disappear when the browsing data is cleared, and private windows forget them when they close. The app says this on the profile screen and in the profile menu. A profile can be downloaded as one backup file (all maps and saved versions) and restored in any browser. If the browser refuses to save, for example because its storage is full, the app shows a warning and keeps the unsaved map open.

## Features

| Area | What works |
|---|---|
| Languages | English and German, switchable on the profile screen and in the profile menu |
| Profiles | Create a profile or pick an existing one; each profile has its own maps (separate IndexedDB database). No passwords. Backup and restore of whole profiles |
| Drawing | Double-click to add a concept; drag from a dot to link; drop on empty space to create a new linked concept; edit text in place; 5 shapes; 8 color themes plus custom colors; font size 10–48 px; resizable nodes; images (image only or with label); undo/redo; copy, paste, duplicate; snap to grid; minimap |
| Layout | Organic, top-down (ELK) and grid layouts; four canvas styles including a dark "night" canvas for projectors |
| Analyze | Degree, betweenness, closeness, density, diameter and mean distance, updated live and shown on the canvas |
| Compare | Compare with a reference map or with a saved version of the same map. Matching: exact, allow typos (1–5; swapped letters count as one typo) or LLM (synonyms and paraphrases, for concepts and propositions). "Ignore case" works with every mode. Options for linking phrases and direction. Shows coverage scores; concepts are colored shared / similar / only in my map; missing elements appear as dashed suggestions that update with the settings |
| Assistant | Map review, discussion of a selected concept or link, chat; structured suggestions shown as dashed elements; "Coach me" (guiding questions) or "Direct feedback" |
| Versions | Save versions; restore one in place, open it as a new map, compare with it, or replay the changes as an animation through one or several versions up to now |
| Storage | Autosave with visible save state, map library, duplicate, delete |
| Import | CSV/TSV/TXT (same format as the R app), CmapTools CXL, JSON |
| Export | PNG, SVG (exactly what is on screen), JSON, CXL, CSV |

## Structure

```
src/lib/model.ts         data model: stable ids, defaults, color themes, canvas styles
src/lib/analysis.ts      network measures + map comparison (port of legacy/shiny-app/functions.R)
src/lib/io.ts            import/export (CSV, CXL, JSON), image downscaling
src/lib/layout.ts        automatic layouts via elkjs
src/lib/storage.ts       profiles, IndexedDB persistence, profile backups
src/lib/llm.ts           OpenAI-compatible client: prompts, suggestions, LLM matching
src/lib/state.svelte.ts  all app state ($state / $derived) and actions in one class
src/lib/geometry.ts      floating-edge paths and arrowheads
src/lib/Canvas.svelte    <SvelteFlow> with bound nodes/edges, empty state, replay controls
src/lib/*.svelte         concept/link components, suggestion ("ghost") elements, inline editor, profile page
src/lib/panels/*.svelte  Properties / Analyze / Compare / Assistant panels, map library
src/lib/ui/*.svelte      Section, Info ("?" explanations), Segmented, Swatches, Logo
src/themes.css           the design: colour palettes, fonts, panels
src/App.svelte           layout, toolbar, shortcuts, autosave/undo effects
legacy/shiny-app/        the original R Shiny app (not maintained)
```

In dev mode the state is available as `window.app` for automated browser tests.

### Explanations in the interface

- **Tooltip** (`title`): one short phrase on every button, option and value: what it is or does.
- **"?" next to a section title** (`Section`'s `info` snippet, `src/lib/ui/Info.svelte`): how something works or what it means.
- **Visible text**: only status, warnings, empty states, and what people must know before acting (where data is stored, what is sent to the language model).

## Not there yet

- Aggregating many maps (class view) and the xlsx import/export of the R app
- Translations (`legacy/shiny-app/language/en.json` of the R app)
- Real-time collaboration
