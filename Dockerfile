FROM rocker/shiny:latest

# Instala dependências de sistema mínimas (incluindo libuv1-dev para o pacote fs)
RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libuv1-dev \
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
    && rm -rf /var/lib/apt/lists/*

# Instala pacotes R pré-compilados e recompila xml2 e fs para as libs locais
RUN R -e "options(repos = c(CRAN = 'https://packagemanager.posit.co/cran/__linux__/noble/latest')); install.packages(c('shiny', 'bslib', 'base64enc', 'httr', 'jsonlite', 'dplyr', 'ggplot2', 'leaflet', 'officer'), Ncpus = 2); install.packages(c('xml2', 'fs'), repos = 'https://cloud.r-project.org/', type = 'source')"

# Copia todos os arquivos do repositório para o servidor
COPY . /srv/shiny-server/

# Porta padrão do Render
EXPOSE 10000

CMD ["R", "-e", "shiny::runApp('/srv/shiny-server/etnobiotechapp.R', host='0.0.0.0', port=10000)"]
