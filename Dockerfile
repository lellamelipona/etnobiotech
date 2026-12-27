FROM rocker/shiny:latest

# Instala dependências de sistema (incluindo GDAL, GEOS, PROJ e UDUNITS para leaflet/sf/raster)
RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libfontconfig1-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    libfreetype6-dev \
    libpng-dev \
    libtiff5-dev \
    libjpeg-dev \
    libgdal-dev \
    libgeos-dev \
    libproj-dev \
    libudunits2-dev \
    libsqlite3-dev \
    cmake \
    && rm -rf /var/lib/apt/lists/*

# Instala todos os pacotes R usados pelo app EtnobioTech v6.7
RUN R -e "install.packages(c('shiny', 'bslib', 'base64enc', 'httr', 'jsonlite', 'dplyr', 'ggplot2', 'leaflet', 'officer', 'readr', 'stringr'), repos='https://cloud.r-project.org/')"

# Copia todos os arquivos do repositório para o servidor
COPY . /srv/shiny-server/

# Porta padrão do Render
EXPOSE 10000

CMD ["R", "-e", "shiny::runApp('/srv/shiny-server/app.R', host='0.0.0.0', port=10000)"]
