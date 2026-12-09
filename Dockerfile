# The app as a Docker image. Started with deploy/compose.yaml (see deploy/README.md).

# same R version as renv.lock; Ubuntu 24.04 (noble)
FROM rocker/r-ver:4.6.1

# system libraries (from the SystemRequirements of the packages installed):
# sf, s2, units (GDAL, GEOS, PROJ, Abseil, udunits), magick, fonts and images
# (ragg, systemfonts, textshaping, gdtools), fs and httpuv (libuv), stringi
# (ICU), xml2, curl, openssl
RUN apt-get update && apt-get install -y --no-install-recommends \
      libgdal-dev libgeos-dev libproj-dev libudunits2-dev libsqlite3-dev \
      libabsl-dev cmake \
      libmagick++-dev \
      libfontconfig1-dev libfreetype6-dev libharfbuzz-dev libfribidi-dev \
      libpng-dev libjpeg-dev libtiff-dev libwebp-dev libcairo2-dev \
      libuv1-dev libicu-dev \
      libxml2-dev libcurl4-openssl-dev libssl-dev zlib1g-dev curl \
    && rm -rf /var/lib/apt/lists/*

# Linux binaries from Posit Package Manager, from the date of renv.lock
ENV RENV_CONFIG_REPOS_OVERRIDE="https://packagemanager.posit.co/cran/__linux__/noble/2026-11-27"

# the packages first: Docker keeps this step until renv.lock or DESCRIPTION change
WORKDIR /build
COPY renv.lock DESCRIPTION deploy/install-packages.R ./
RUN Rscript install-packages.R

# then the app
COPY . /build/roiprotbrowser
RUN R CMD INSTALL --no-docs /build/roiprotbrowser && rm -rf /build

RUN useradd --create-home app
USER app
WORKDIR /home/app
EXPOSE 3838

# DEMO_DATA (set in deploy/compose.yaml): the demo data folder, if there is one
CMD ["R", "-q", "-e", "demo <- Sys.getenv('DEMO_DATA'); app <- if (nzchar(demo)) roiprotbrowser::run_app(demo_data = demo) else roiprotbrowser::run_app(); shiny::runApp(app, host = '0.0.0.0', port = 3838, launch.browser = FALSE)"]
