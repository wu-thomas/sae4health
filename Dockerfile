FROM rocker/shiny:4.4

ENV DEBIAN_FRONTEND=noninteractive

RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential \
    cmake \
    curl \
    g++ \
    gdal-bin \
    git \
    gfortran \
    libcurl4-openssl-dev \
    libfontconfig1-dev \
    libfribidi-dev \
    libgdal-dev \
    libgeos-dev \
    libglpk40 \
    libharfbuzz-dev \
    libjpeg-dev \
    libpng-dev \
    libproj-dev \
    libssl-dev \
    libtiff5-dev \
    libudunits2-dev \
    libuv1-dev \
    libxml2-dev \
    make \
    pandoc \
    zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /srv/shiny-server

COPY renv.lock renv.lock
COPY renv renv

RUN R -e "utils::install.packages('renv', repos = 'https://cloud.r-project.org')"

RUN --mount=type=secret,id=github_pat \
    R -e "if (file.exists('/run/secrets/github_pat')) Sys.setenv(GITHUB_PAT = readLines('/run/secrets/github_pat')); \
      options(repos = c( \
        CRAN = 'https://cloud.r-project.org', \
        INLA = 'https://inla.r-inla-download.org/R/testing' \
      )); \
      renv::restore( \
        project = '/srv/shiny-server', \
        lockfile = '/srv/shiny-server/renv.lock', \
        repos = getOption('repos'), \
        exclude = 'INLA', \
        prompt = FALSE \
      )"

# Install the INLA version pinned in renv.lock directly from its tarball URL.
# renv can't reliably locate older INLA releases (INLA's repo index lists only
# the newest one), and the large tarball needs a long timeout plus retries.
RUN R -e "options(timeout = 3600); \
      v <- renv::lockfile_read('/srv/shiny-server/renv.lock')\$Packages\$INLA\$Version; \
      url <- sprintf('https://inla.r-inla-download.org/R/testing/src/contrib/INLA_%s.tar.gz', v); \
      dest <- file.path(tempdir(), basename(url)); \
      libs <- unique(c(renv::paths\$library(project = '/srv/shiny-server'), .libPaths())); \
      lib <- dirname(find.package('fmesher', lib.loc = libs)); \
      for (i in 1:3) { \
        ok <- !inherits(try(download.file(url, dest, mode = 'wb')), 'try-error') && isTRUE(file.size(dest) > 1e6); \
        if (ok) break; \
        Sys.sleep(30 * i) \
      }; \
      if (!ok) stop('Could not download ', url); \
      install.packages(dest, repos = NULL, type = 'source', lib = lib); \
      if (!requireNamespace('INLA', lib.loc = c(lib, .libPaths()))) stop('INLA failed to install')"

COPY . .

EXPOSE 3838

CMD ["R", "-e", "setwd('/srv/shiny-server'); app <- source('app.R', chdir = TRUE)$value; shiny::runApp(app, host = '0.0.0.0', port = 3838)"]
