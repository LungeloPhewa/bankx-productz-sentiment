# syntax=docker/dockerfile:1
# ---------------------------------------------------------------------------
# Computational environment for the BankX Product Z sentiment project.
#
# Layers, from least to most frequently changed, so rebuilds reuse the cache:
#   1. R (pinned via the rocker/r-ver tag) and Linux system libraries
#   2. Quarto (pinned version)
#   3. Python + TensorFlow/Keras (pinned in requirements.txt)
#   4. R packages restored from renv.lock (exact versions)
#   5. Project source code
#
# Build:  docker build -t bankx-productz-sentiment .
# Run:    docker run --rm -v "$PWD":/project bankx-productz-sentiment make all
# For bit-level reproducibility, pin the base image by digest, e.g.
#   FROM rocker/r-ver:4.5.3@sha256:<digest>
# (obtain the digest with `docker buildx imagetools inspect rocker/r-ver:4.5.3`).
# ---------------------------------------------------------------------------
FROM rocker/r-ver:4.5.3

ARG QUARTO_VERSION=1.11.9

ENV LANG=en_US.UTF-8 \
    LC_ALL=en_US.UTF-8 \
    TZ=Africa/Johannesburg \
    RENV_PATHS_LIBRARY=/opt/renv/library \
    RENV_PATHS_CACHE=/opt/renv/cache \
    RENV_CONFIG_PAK_ENABLED=FALSE \
    RETICULATE_PYTHON=/opt/venv/bin/python \
    TF_CPP_MIN_LOG_LEVEL=2 \
    TF_DETERMINISTIC_OPS=1 \
    TF_ENABLE_ONEDNN_OPTS=0 \
    TF_NUM_INTRAOP_THREADS=1 \
    TF_NUM_INTEROP_THREADS=1 \
    CUDA_VISIBLE_DEVICES=""

# 1. System libraries needed to compile R packages
#    (libgsl for topicmodels; graphics/text libraries for ggplot2 and friends)
RUN apt-get update && apt-get install -y --no-install-recommends \
      libgsl-dev libxml2-dev libcurl4-openssl-dev libssl-dev \
      libfontconfig1-dev libfreetype6-dev libharfbuzz-dev libfribidi-dev \
      libpng-dev libjpeg-dev libtiff5-dev libicu-dev zlib1g-dev \
      libuv1-dev libglpk-dev libgmp-dev \	
      python3 python3-venv python3-dev \
      make git curl ca-certificates locales \
    && sed -i 's/# en_US.UTF-8/en_US.UTF-8/' /etc/locale.gen && locale-gen \
    && rm -rf /var/lib/apt/lists/*

# 2. Quarto (bundles Pandoc)
RUN curl -fsSL -o /tmp/quarto.deb \
      "https://github.com/quarto-dev/quarto-cli/releases/download/v${QUARTO_VERSION}/quarto-${QUARTO_VERSION}-linux-amd64.deb" \
    && apt-get update && apt-get install -y --no-install-recommends /tmp/quarto.deb \
    && rm -f /tmp/quarto.deb && rm -rf /var/lib/apt/lists/*

# 3. Python environment for TensorFlow/Keras, used by R through reticulate
COPY requirements.txt /tmp/requirements.txt
RUN python3 -m venv /opt/venv \
    && /opt/venv/bin/pip install --no-cache-dir --upgrade pip \
    && /opt/venv/bin/pip install --no-cache-dir -r /tmp/requirements.txt

# 4. R packages at the exact versions recorded in renv.lock
WORKDIR /project
COPY renv.lock .Rprofile DESCRIPTION ./
COPY renv/activate.R renv/settings.json renv/
RUN R -q -e "renv::restore(prompt = FALSE)" \
    && R -q -e "renv::isolate()" \
    && rm -rf /opt/renv/cache

# 5. Project source
COPY . .

CMD ["make", "all"]
