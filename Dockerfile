# ConceptMappR as a container: nginx serves the app and, optionally, forwards the
# assistant's requests to a language model server (so the browser only talks to this
# site, and an API key stays on the server). Configured at start, see docker/README.md.
#
#   docker build -t conceptmappr .
#   docker run -p 8080:8080 -e LLM_UPSTREAM=http://my-llm:11434/v1 -e LLM_MODEL=llama3.1:8b -e LLM_LOCKED=true conceptmappr

FROM node:22-alpine AS build
WORKDIR /app
COPY package.json package-lock.json ./
RUN npm ci
COPY . .
# Served from the root of the site; set e.g. /conceptmappr/ to serve it from a subpath.
ARG BASE_PATH=/
RUN BASE_PATH=$BASE_PATH npm run build

FROM nginx:1.29-alpine
COPY --from=build /app/dist /usr/share/nginx/html
COPY docker/40-conceptmappr.sh /docker-entrypoint.d/40-conceptmappr.sh
RUN chmod +x /docker-entrypoint.d/40-conceptmappr.sh && rm -f /etc/nginx/conf.d/default.conf
EXPOSE 8080
