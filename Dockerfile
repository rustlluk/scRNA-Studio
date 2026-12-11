FROM ollama/ollama:0.40.21@sha256:8079c3b9ed3c128e1eb2f5f59157f5ad895b7050eb8a9fcd4c06f496b282c3fd AS ollama

FROM rocker/r-ver:4.6.2@sha256:b344cf44c8cfb787d9e091cb88a9694fbc771e7600edaa7b545030babfc05bf3

RUN apt-get update && apt-get install -y --no-install-recommends \
    curl libcurl4-openssl-dev libglpk-dev libgmp-dev libhdf5-dev libicu-dev \
    libpng-dev libssl-dev libuv1-dev libxml2-dev pkg-config \
    && rm -rf /var/lib/apt/lists/*

ENV CRAN=https://p3m.dev/cran/__linux__/resolute/2026-12-10 \
    R_LIBS_SITE=/opt/scrna-studio/library \
    R_LIBS_USER=/opt/scrna-studio/library \
    RENV_PATHS_CACHE=/opt/scrna-studio/cache \
    RENV_CONFIG_CACHE_ENABLED=false \
    HOME=/tmp
WORKDIR /workspace
COPY renv.lock /opt/scrna-studio/renv.lock
RUN mkdir -p "$R_LIBS_SITE" /tmp/renv-bootstrap \
    && Rscript --vanilla -e 'repo <- Sys.getenv("CRAN"); options(repos = c(CRAN = repo)); install.packages("renv", lib = "/tmp/renv-bootstrap"); .libPaths(c("/tmp/renv-bootstrap", .Library)); Sys.setenv(RENV_CONFIG_REPOS_OVERRIDE = repo); renv::restore(lockfile = "/opt/scrna-studio/renv.lock", library = Sys.getenv("R_LIBS_SITE"), prompt = FALSE)' \
    && rm -rf /tmp/renv-bootstrap
# Only copy the runtime. Studio starts its own loopback server on demand.
COPY --from=ollama /usr/bin/ollama /usr/local/bin/ollama
ARG OLLAMA_CUDA=0
RUN --mount=type=bind,from=ollama,source=/usr/lib/ollama,target=/tmp/ollama \
    mkdir -p /usr/local/lib/ollama \
    && find /tmp/ollama -maxdepth 1 ! -type d -exec cp -a -t /usr/local/lib/ollama/ {} + \
    && if [ "$OLLAMA_CUDA" = 1 ]; then cp -a /tmp/ollama/*cuda* /usr/local/lib/ollama/; fi
COPY analysis /tmp/analysis
RUN R CMD INSTALL --library="$R_LIBS_SITE" /tmp/analysis && rm -rf /tmp/analysis
