# Tela Lucis: the API (Nest, run with tsx as in development) and the web app (Vite, built and
# served by nginx, which passes /api to the API). Build a target:
#   docker build --target api -t tela-lucis-api .
#   docker build --target worker -t tela-lucis-worker .   (the e-book worker, with Calibre)
#   docker build --target web -t tela-lucis-web .
# or run everything, with Postgres and the migrations, with docker compose (docker-compose.yml).

ARG NODE_VERSION=22.17.1

# --- building the web app ---
FROM node:${NODE_VERSION}-slim AS web-build
WORKDIR /app/web

COPY web/package.json web/package-lock.json ./
RUN npm ci

# the web app imports ../lib/lib.ts (components/pager.ts), ../core/latin_words.ts
# (components/book_page.ts, api.ts) and ../core/parallel_rows.ts (components/parallel_page.ts)
COPY lib /app/lib
COPY core/latin_words.ts core/parallel_rows.ts core/note_cards.ts /app/core/
COPY web ./
RUN npx vite build

# --- the API, its CLI commands and the migrations ---
FROM node:${NODE_VERSION}-slim AS api
WORKDIR /app

# all dependencies, dev ones too: the API runs its TypeScript with tsx, a dev dependency (so
# NODE_ENV is set only after installing)
COPY package.json package-lock.json ./
RUN npm ci && npm cache clean --force
ENV NODE_ENV=production NPM_CONFIG_UPDATE_NOTIFIER=false

COPY tsconfig.json types.ts migrate.ts api.yaml ./
COPY actions ./actions
COPY api ./api
COPY book_importers ./book_importers
COPY cli ./cli
COPY core ./core
COPY lib ./lib
COPY migrations ./migrations
COPY model ./model
# the built app's index.html, which the API fills in with each public page's title, description
# and content for search engines (api/seo.service.ts)
COPY --from=web-build /app/web/dist/index.html ./web/dist/index.html

# the .mobi files (lib/ebook_files.ts, EBOOK_CACHE_DIR): a folder the node user owns, so the
# ebooks volume mounted there (docker-compose.yml) is made writable by it
RUN mkdir -p /app/ebooks && chown node:node /app/ebooks

USER node
EXPOSE 3000
CMD ["npx", "tsx", "api/main.ts"]

# --- the e-book worker: the API's code, with Calibre, making the .mobi files readers ask for ---
FROM node:${NODE_VERSION}-slim AS worker
WORKDIR /app

# Calibre's ebook-convert, which makes .mobi files of the books' EPUBs (lib/ebook.ts): Debian's
# calibre, without its recommended extras (most of the image's size), installed before the code
# so a change to the code doesn't install it again. QT_QPA_PLATFORM=offscreen: Calibre's Qt runs
# with no display.
RUN apt-get update \
  && apt-get install -y --no-install-recommends calibre \
  && rm -rf /var/lib/apt/lists/*
ENV QT_QPA_PLATFORM=offscreen NODE_ENV=production NPM_CONFIG_UPDATE_NOTIFIER=false

COPY --from=api /app /app
RUN mkdir -p /app/ebooks && chown node:node /app/ebooks

USER node
CMD ["npx", "tsx", "cli/main.ts", "ebook-worker"]

# --- the web app, served by nginx ---
FROM nginx:1.29-alpine AS web
COPY docker/nginx.conf /etc/nginx/conf.d/default.conf
COPY --from=web-build /app/web/dist /usr/share/nginx/html
EXPOSE 80
