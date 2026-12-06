#!/bin/sh
# Runs when the container starts (before nginx): writes the app's settings (config.js)
# and the nginx site from environment variables.
#
#   LLM_UPSTREAM  OpenAI-compatible server that /llm is forwarded to, e.g. http://ollama:11434/v1
#   LLM_API_KEY   API key for LLM_UPSTREAM; added by nginx, never sent to the browser
#   LLM_ENDPOINT  endpoint the browser uses (default: /llm when LLM_UPSTREAM is set)
#   LLM_MODEL     model to use
#   LLM_LOCKED    true: users cannot change endpoint and model (default: false)
set -eu

html=/usr/share/nginx/html
# Path the app is served from (from the build), e.g. / or /conceptmappr/
base=$(sed -n 's#.*src="\(/[^"]*\)assets/index-.*#\1#p' "$html/index.html" | head -n 1)
base=${base:-/}

js() { printf '%s' "$1" | sed 's/\\/\\\\/g; s/"/\\"/g'; }

upstream=${LLM_UPSTREAM:-}
endpoint=${LLM_ENDPOINT:-}
[ -n "$upstream" ] && [ -z "$endpoint" ] && endpoint="${base}llm"
locked=false
case "${LLM_LOCKED:-false}" in true | TRUE | True | 1 | yes) locked=true ;; esac
if [ "$locked" = true ] && [ -z "$endpoint" ]; then
  echo "conceptmappr: LLM_LOCKED is set, but neither LLM_UPSTREAM nor LLM_ENDPOINT: everyone uses Ollama on their own computer" >&2
fi

llm=""
[ -n "$endpoint" ] && llm="$llm baseUrl: \"$(js "$endpoint")\","
[ -n "${LLM_MODEL:-}" ] && llm="$llm model: \"$(js "$LLM_MODEL")\","
[ "$locked" = true ] && llm="$llm locked: true,"
printf '// Written when the container started (docker/40-conceptmappr.sh).\nwindow.CONCEPTMAPPR_CONFIG = { llm: {%s } };\n' "$llm" > "$html/config.js"

proxy=""
if [ -n "$upstream" ]; then
  auth=""
  [ -n "${LLM_API_KEY:-}" ] && auth="proxy_set_header Authorization \"Bearer ${LLM_API_KEY}\";"
  proxy="
  # The assistant's requests, forwarded to the language model server.
  location ${base}llm/ {
    proxy_pass ${upstream%/}/;
    proxy_http_version 1.1;
    proxy_ssl_server_name on;
    proxy_set_header Origin \"\";  # same site; servers like Ollama would reject an unknown origin
    ${auth}
    proxy_buffering off;           # answers are streamed
    proxy_read_timeout 600s;       # local models can be slow
    proxy_send_timeout 600s;
    client_max_body_size 20m;
  }"
fi

cat > /etc/nginx/conf.d/conceptmappr.conf <<CONF
server {
  listen 8080;
  server_tokens off;
  root /usr/share/nginx/html;
  add_header X-Content-Type-Options nosniff always;
  add_header Referrer-Policy no-referrer always;

  location = ${base}config.js { alias $html/config.js; add_header Cache-Control "no-store"; }
  location ${base}assets/ { alias $html/assets/; add_header Cache-Control "public, max-age=31536000, immutable"; }
  location ${base} { alias $html/; index index.html; add_header Cache-Control "no-cache"; }
${proxy}
}
CONF

echo "conceptmappr: endpoint=${endpoint:-<visitor's own Ollama>} model=${LLM_MODEL:-<default>} locked=$locked forwarding=${upstream:-off}"
