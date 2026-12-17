ARG UBUNTU=ubuntu:22.04@sha256:bac26e1aea1b05d776ee5ea7e107282e40418d3c44270a0e736f12554c5213a1
ARG NOBLE=ubuntu:24.04@sha256:168a88cc61bdd95c8f871e3903d4e0a525e340c2b28a70dadd6d1503ecc7c391
FROM ${UBUNTU} AS ollama
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates curl zstd \
    && rm -rf /var/lib/apt/lists/*
COPY analysis/DESCRIPTION /build/DESCRIPTION
COPY THIRD_PARTY_LICENSES.md /build/THIRD_PARTY_LICENSES.md
COPY packaging/CUDA_NOTICE.txt /build/CUDA_NOTICE.txt
COPY packaging/bundle-ollama /build/bundle-ollama
RUN --mount=type=tmpfs,target=/tmp \
    VERSION=$(sed -n 's/^Version:[[:space:]]*//p' /build/DESCRIPTION | tr -d '\r') \
    && bash /build/bundle-ollama /ollama /cuda-archives "$VERSION"
RUN install -m 644 /etc/ssl/certs/ca-certificates.crt /ollama/ca-certificates.crt \
    && install -m 644 /usr/share/doc/ca-certificates/copyright /ollama/CA-LICENSE

FROM ${UBUNTU} AS r-deps
ARG DEBIAN_FRONTEND=noninteractive
RUN apt-get update && apt-get install -y --no-install-recommends \
    ca-certificates curl g++ gcc gfortran make pkg-config libopenblas-dev \
    libbz2-dev libcairo2-dev libcurl4-openssl-dev libdeflate-dev libglpk-dev \
    libgmp-dev libhdf5-dev libicu-dev liblzma-dev libpcre2-dev libpng-dev \
    libssl-dev libtirpc-dev libuv1-dev libxml2-dev libzstd-dev zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /build
RUN curl --fail --location --silent --show-error \
      https://cdn.posit.co/r/ubuntu-2204/pkgs/r-4.6.2_1_amd64.deb -o /tmp/runtime.deb \
    && printf '%s  %s\n' 64073cd23a96ce2cdf229e35798996b28173c5bb5fb1798eb36417025ec7295d /tmp/runtime.deb | sha256sum -c - \
    && dpkg-deb -x /tmp/runtime.deb /tmp/studio-r \
    && mkdir -p /opt/scrna-studio/library \
    && mv /tmp/studio-r/opt/R/4.6.2 /opt/scrna-studio/runtime \
    && sed -i 's|/opt/R/4.6.2|/opt/scrna-studio/runtime|g' \
         /opt/scrna-studio/runtime/bin/R /opt/scrna-studio/runtime/lib/R/bin/R \
         /opt/scrna-studio/runtime/lib/R/etc/Makeconf /opt/scrna-studio/runtime/lib/R/etc/ldpaths \
    && rm -rf /tmp/runtime.deb /tmp/studio-r
ENV PATH="/opt/scrna-studio/runtime/bin:${PATH}" \
    R_HOME=/opt/scrna-studio/runtime/lib/R \
    RHOME=/opt/scrna-studio/runtime/lib/R \
    R_LIBS_SITE=/opt/scrna-studio/library \
    R_LIBS_USER=/opt/scrna-studio/library
COPY renv.lock packaging/restore.R /build/
RUN Rscript --vanilla restore.R renv.lock /opt/scrna-studio/library https://p3m.dev/cran/__linux__/jammy/2026-12-10

FROM r-deps AS packages
RUN apt-get update && apt-get install -y --no-install-recommends \
    file fonts-dejavu-core patchelf libpango-1.0-0 libpangocairo-1.0-0 \
    libreadline8 libtcl8.6 libtiff5 libtk8.6 libxt6 \
    && rm -rf /var/lib/apt/lists/*
COPY analysis /build/analysis
RUN R CMD INSTALL --library=/opt/scrna-studio/library analysis

COPY app.R run-app.R /opt/scrna-studio/app/
COPY ui /opt/scrna-studio/app/ui
COPY www /opt/scrna-studio/app/www
COPY demo /opt/scrna-studio/app/demo
COPY desktop /build/desktop
COPY packaging/bundle-desktop.py /build/packaging/bundle-desktop.py
RUN apt-get update && apt-get install -y --no-install-recommends python3 unzip \
    && rm -rf /var/lib/apt/lists/* \
    && python3 packaging/bundle-desktop.py /opt/scrna-studio
COPY --chmod=755 packaging/linux/launch /opt/scrna-studio/launch
COPY renv.lock LICENSE THIRD_PARTY_LICENSES.md /opt/scrna-studio/
COPY packaging/linux/build-packages packaging/linux/control packaging/linux/fonts.conf packaging/linux/scrna-studio* /build/linux/
RUN --mount=from=ollama,source=/ollama,target=/opt/scrna-studio/ollama \
    --mount=from=ollama,source=/cuda-archives,target=/cuda-archives \
    --mount=type=tmpfs,target=/tmp \
    VERSION=$(sed -n 's/^Version:[[:space:]]*//p' /build/analysis/DESCRIPTION | tr -d '\r') \
    && mkdir /out \
    && bash linux/build-packages /opt/scrna-studio /out "$VERSION" \
    && cp /cuda-archives/*.tar.gz /out/

# Check the portable image before installing any desktop dependencies.
# Each test runs offline, with a fresh home and the same two installer files.
FROM ${UBUNTU} AS jammy-verify
COPY packaging/smoke.R packaging/linux/verify /test/
RUN --network=none --mount=from=packages,source=/out,target=/out --mount=type=tmpfs,target=/home --mount=type=tmpfs,target=/tmp \
    bash /test/verify appimage
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates xdg-utils \
    libgtk-3-0 libnss3 libasound2 libgbm1 libcups2 \
    && rm -rf /var/lib/apt/lists/*
RUN --network=none --mount=from=packages,source=/out,target=/out --mount=type=tmpfs,target=/opt \
    bash /test/verify deb && sha256sum /out/* > /verified.sha256

FROM ${NOBLE} AS noble-verify
# Each test unpacks several GiB in memory. Start Noble only after Jammy
# finishes, then check the same two files against Jammy's checksums.
COPY --from=jammy-verify /verified.sha256 /jammy.sha256
COPY packaging/smoke.R packaging/linux/verify /test/
RUN --network=none --mount=from=packages,source=/out,target=/out --mount=type=tmpfs,target=/home --mount=type=tmpfs,target=/tmp \
    bash /test/verify appimage
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates xdg-utils \
    libgtk-3-0t64 libnss3 libasound2t64 libgbm1 libcups2t64 \
    && rm -rf /var/lib/apt/lists/*
RUN --network=none --mount=from=packages,source=/out,target=/out --mount=type=tmpfs,target=/opt \
    bash /test/verify deb && sha256sum --check /jammy.sha256

FROM packages AS verified
COPY --from=noble-verify /jammy.sha256 /verified.sha256
RUN sha256sum --check /verified.sha256

FROM scratch AS artifact
COPY --from=verified /out/ /
