FROM rocker/shiny:latest

ENV DEBIAN_FRONTEND=noninteractive
ENV RENV_CONFIG_PAK_ENABLED=FALSE
ENV APPLICATION_LOGS_TO_STDOUT=FALSE

# Install system dependencies for R packages (including gmp, openssl, tidyverse, plotly, rmarkdown)
RUN apt-get update && apt-get install -y --no-install-recommends \
    ca-certificates \
    curl \
    git \
    libcurl4-openssl-dev \
    libfontconfig1-dev \
    libfreetype6-dev \
    libfribidi-dev \
    libgmp-dev \
    libharfbuzz-dev \
    libjpeg-dev \
    libpng-dev \
    libssl-dev \
    libtiff5-dev \
    libuv1-dev \
    libxml2-dev \
    libudunits2-dev \
    make \
    pandoc \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /xrf_parserr

# Install renv and initialize project environment
RUN R -e "install.packages('renv', repos = 'https://cloud.r-project.org')"
COPY . .
RUN R -e "renv::restore(prompt = FALSE)"

EXPOSE 3838

CMD ["R", "-e", "shiny::runApp('xrf_parserr', host = '0.0.0.0', port = 3838)"]