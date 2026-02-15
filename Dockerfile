# 1. Base Image
# Using rocker/shiny as the base image
FROM rocker/shiny:latest

# 2. MANDATORY REPOSITORY LINK
# Link to repository: https://github.com/mitre/hse-mwi

# 3. Working Directory
WORKDIR /app

# 4. System Dependencies
# Installing system libraries. uuid-dev is CRITICAL for tigris.
RUN apt-get update && apt-get install -y \
    build-essential \
    libcurl4-gnutls-dev \
    libssl-dev \
    libxml2-dev \
    libgdal-dev \
    libgeos-dev \
    libproj-dev \
    libudunits2-dev \
    libsqlite3-dev \
    libprotobuf-dev \
    protobuf-compiler \
    libjq-dev \
    gdal-bin \
    uuid-dev \
    && apt-get clean \
    && rm -rf /var/lib/apt/lists/*

# 5. R Package Dependencies (THE REAL FIX)
# We use 'noble' (Ubuntu 24.04) binaries because rocker/shiny:latest is based on Noble.
# This matches the system libraries correctly and installs VERY FAST (no compiling).
RUN R -e "install.packages(c('sf', 'tigris', 'leaflet'), repos='https://packagemanager.posit.co/cran/__linux__/noble/latest')" \
    && R -e "if (!require('tigris')) stop('CRITICAL ERROR: Tigris failed to install')"

# Install the rest of the packages using the same binary repo
RUN R -e "install.packages(c('readxl', 'writexl', 'htmltools', 'shiny', 'RColorBrewer', 'plotly', 'ggbeeswarm', 'shinyWidgets', 'sass', 'shinycssloaders', 'shinyBS', 'DT', 'dplyr'), repos='https://packagemanager.posit.co/cran/__linux__/noble/latest')"

# 6. Copy Files
COPY . /app

# 7. Expose Port
EXPOSE 5000

# 8. Run Command
CMD ["R", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = 5000)"]