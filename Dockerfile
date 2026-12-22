# ===========================================================================
# Stage 1: Dependencies (cached layer -- only rebuilds when DESCRIPTION changes)
# ===========================================================================
FROM rocker/r-ver:4.6.1 AS deps

# Headless rgl (no X11 display in Docker)
ENV RGL_USE_NULL=TRUE

# System libraries needed by R packages
RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libmagick++-dev \
    librsvg2-dev \
    libpng-dev \
    libgl1-mesa-dev \
    libglu1-mesa-dev \
    libfreetype6-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    libfontconfig1-dev \
    libtiff5-dev \
    libjpeg-dev \
    libwebp-dev \
    zlib1g-dev \
    libuv1-dev \
    git \
    && rm -rf /var/lib/apt/lists/*

# Copy only dependency-defining file for cache optimization
COPY DESCRIPTION /tmp/pkg/DESCRIPTION

# Install all R packages (PPM binaries where available)
RUN Rscript -e " \
  install.packages('remotes', repos='https://cloud.r-project.org'); \
  # Imports \
  install.packages(c('Rcpp', 'ggplot2', 'ggfx', 'viridis', 'config', 'cli', 'rlang'), \
    repos='https://cloud.r-project.org'); \
  # Shiny runtime dependencies \
  install.packages(c('shiny', 'bslib', 'bsicons', 'shinyjs', 'colourpicker', 'waiter', \
    'rsvg', 'magick', 'zip', 'scales', 'ambient', 'png', 'base64enc', \
    'deldir', 'snic', 'ggforce', 'data.table'), \
    repos='https://cloud.r-project.org'); \
  # GitHub-only packages \
  remotes::install_github('stla/RCDT'); \
"

# install.packages() only warns when a package fails, so stop the build here
RUN Rscript -e " \
  required <- c('Rcpp', 'ggplot2', 'ggfx', 'viridis', 'config', 'cli', 'rlang', \
    'shiny', 'bslib', 'bsicons', 'shinyjs', 'colourpicker', 'waiter', \
    'rsvg', 'magick', 'zip', 'scales', 'ambient', 'png', 'base64enc', \
    'deldir', 'snic', 'ggforce', 'data.table', 'RCDT'); \
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]; \
  if (length(missing)) stop('R packages failed to install: ', paste(missing, collapse = ', ')); \
"

# ===========================================================================
# Stage 2: Application (fast rebuild on code changes)
# ===========================================================================
FROM deps AS app

# Set ImageMagick's max-memory-request policy (commented out as packaged)
RUN sed -i 's|^</policymap>|  <policy domain="system" name="max-memory-request" value="512MiB"/>\n&|' \
      /etc/ImageMagick-6/policy.xml && \
    grep -q '^  <policy domain="system" name="max-memory-request" value="512MiB"/>$' \
      /etc/ImageMagick-6/policy.xml

# Create app user (HF Spaces runs as uid 1000)
RUN useradd -m -u 1000 appuser

# Copy package source and install (compiles Rcpp C++)
COPY . /tmp/jigsawR-src
RUN cd /tmp/jigsawR-src && \
    R CMD INSTALL --no-test-load . && \
    rm -rf /tmp/jigsawR-src

# Set up the Shiny app directory
RUN mkdir -p /app/output
COPY inst/shiny-app/ /app/
COPY inst/config.yml /app/config.yml

RUN chown -R appuser:appuser /app

USER appuser
WORKDIR /app

EXPOSE 7860

# Shiny >= 1.16 refuses WebSocket handshakes whose Origin does not match the
# request's Host or X-Forwarded-Host (and X-Forwarded-Proto, when set). Allow
# the Space's public origin in case the proxy rewrites them.
ENV SHINY_WEBSOCKET_ALLOWED_ORIGINS=https://pjt222-jigsawr.hf.space

CMD ["Rscript", "-e", "shiny::runApp('/app', host='0.0.0.0', port=7860, launch.browser=FALSE)"]
