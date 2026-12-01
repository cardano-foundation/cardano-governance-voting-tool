# Use a Python image with uv pre-installed to build the backend server
FROM ghcr.io/astral-sh/uv:python3.14-alpine AS backend-builder

# Install the server into `/backend`
WORKDIR /backend

# Get the architecture using ARG
ARG TARGETARCH

# Set the typst compiler download URL based on architecture
RUN if [ "$TARGETARCH" = "amd64" ]; then \
    ARCHIVE_NAME="typst-x86_64-unknown-linux-musl"; \
    elif [ "$TARGETARCH" = "arm64" ]; then \
    ARCHIVE_NAME="typst-aarch64-unknown-linux-musl"; \
    else \
    echo "Unsupported architecture: $TARGETARCH"; \
    exit 1; \
    fi && \
    wget "https://github.com/typst/typst/releases/download/v0.15.1/$ARCHIVE_NAME.tar.xz" -O "$ARCHIVE_NAME.tar.xz" && \
    tar xf "$ARCHIVE_NAME.tar.xz" && \
    mv "${ARCHIVE_NAME}/typst" .

# Copy the typst template for rationales
COPY backend/template.typ template.typ

# Pre-fetch the typst packages imported by the template, so the runtime image
# never needs to download them (it runs as an unprivileged user on a read-only
# filesystem). Compiling a file with just the imports downloads them.
ENV TYPST_PACKAGE_CACHE_PATH=/backend/typst-packages
RUN grep '^#import "@' template.typ > prefetch.typ && \
    ./typst compile prefetch.typ prefetch.pdf && \
    rm prefetch.typ prefetch.pdf

# Enable bytecode compilation
ENV UV_COMPILE_BYTECODE=1

# Copy from the cache instead of linking since it's a mounted volume
ENV UV_LINK_MODE=copy

# Install the project's dependencies using the lockfile and settings
RUN --mount=type=cache,target=/root/.cache/uv \
    --mount=type=bind,source=backend/uv.lock,target=uv.lock \
    --mount=type=bind,source=backend/pyproject.toml,target=pyproject.toml \
    uv sync --frozen --no-install-project --no-dev

# Then, add the rest of the project source code and install it
# Installing separately from its dependencies allows optimal layer caching
ADD backend .
RUN --mount=type=cache,target=/root/.cache/uv \
    uv sync --frozen --no-dev

# ---------------------------------------------------------

# Use a Node image with npm pre-installed to build the frontend Elm app
FROM node:lts AS frontend-builder

# Install brotli to compress static files
RUN apt update && apt install -y brotli

# Install the dev dependencies, Elm, etc.
WORKDIR /frontend
RUN --mount=type=bind,source=frontend/package.json,target=package.json \
    --mount=type=bind,source=frontend/package-lock.json,target=package-lock.json \
    npm ci

# Then add the code and build the frontend app
ENV ELM_HOME=elm-home/elm-stuff
ADD frontend .
RUN npm run vdom:patch
RUN npm run make
RUN npm run css
RUN npm run compress

# ---------------------------------------------------------

# Then use the final image for the server without uv
# and with the compiled frontend app into /frontend/static/
FROM python:3.14-alpine
# It is important to use the image that matches the builder,
# as the path to the Python executable must be the same.

# Fonts for the generated Open Graph proposal cards (Pillow needs a real TTF).
RUN apk add --no-cache font-dejavu

# Unprivileged user to run the server. All the files below stay owned by root
# and are thus read-only for this user: even if a bug allowed writing files,
# the app code, its dependencies and the frontend templates cannot be modified.
RUN addgroup -S app && adduser -S -G app -H -h /nonexistent app

# Copy the python server code
COPY --from=backend-builder /backend/.venv /backend/.venv
COPY --from=backend-builder /backend/server.py /backend/server.py
COPY --from=backend-builder /backend/og_card.py /backend/og_card.py

# Static assets for the Open Graph card renderer (background + optional fonts)
COPY --from=backend-builder /backend/assets /backend/assets

# Copy the typst compiler and template
COPY --from=backend-builder /backend/typst /backend/.venv/bin/typst
COPY --from=backend-builder /backend/template.typ /backend/template.typ
COPY --from=backend-builder /backend/typst-packages /backend/typst-packages
ENV TYPST_PACKAGE_CACHE_PATH=/backend/typst-packages

# Copy the compiled frontend code
COPY --from=frontend-builder /frontend/static /frontend/static

# Run the FastAPI server
# Uses `--host 0.0.0.0` to allow access from outside the container.
# `--limit-concurrency` makes uvicorn answer 503 instead of piling up requests
# (and memory) when overloaded. Python must not try to write bytecode caches.
WORKDIR /backend
ENV PATH="$PATH:/backend/.venv/bin"
ENV PYTHONDONTWRITEBYTECODE=1
USER app
CMD ["uvicorn", "server:app", "--host", "0.0.0.0", "--port", "8000", "--limit-concurrency", "100"]
