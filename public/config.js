// Settings of this deployment, read when the app starts. Edit this file on the web
// server (no rebuild needed); the Docker image writes it from environment variables.
// Left empty, the assistant uses Ollama on each visitor's own computer, and everyone
// can choose endpoint and model under Assistant → Connection.
//
// window.CONCEPTMAPPR_CONFIG = {
//   llm: {
//     baseUrl: '/llm/v1',      // OpenAI-compatible endpoint the browser uses
//     model: 'llama3.1:8b',    // model to use
//     locked: true,            // users cannot change endpoint, API key and model
//   },
// };
window.CONCEPTMAPPR_CONFIG = {};
