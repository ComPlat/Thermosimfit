FROM rocker/shiny:4.6.1

RUN apt-get update && apt-get install -y \
  --no-install-recommends \
  git-core \
  libssl-dev \
  curl \
  libcurl4-gnutls-dev \
  libsodium-dev \
  libxml2-dev \
  libicu-dev \
  libuv1-dev \
  && apt-get clean \
  && rm -rf /var/lib/apt/lists/*

ENV _R_SHLIB_STRIP_=true
ENV SHINY_LOG_STDERR=1

RUN install2.r --error --skipinstalled \
  shiny \
  DT \
  bslib \
  shinyjs \
  ggplot2 \
  patchwork \
  R6 \
  sensitivity \
  openxlsx \
  callr \
  ks \
  nnls \
  jsonlite \
  readxl \
  Rcpp \
  RcppThread \
  sundials \
  httr \
  openssl \
  jose \
  remotes

# Only needed for the data exchange with the Chemotion ELN
RUN Rscript -e 'remotes::install_github("ComPlat/OpenStats", subdir = "comeln", upgrade = "never")' \
  && Rscript -e 'library(COMELN)'

COPY ./tsf/ /tmp/tsf
RUN R CMD INSTALL /tmp/tsf && rm -rf /tmp/tsf

# Enables the import from the ELN
ENV RUN_MODE=SERVER

EXPOSE 3838
CMD ["Rscript", "-e", "tsf::runApp(3838)"]
