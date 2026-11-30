FROM ghcr.io/rocker-org/r-ver:4.6.1

ENV DEBIAN_FRONTEND=noninteractive \
    RENV_CONFIG_CACHE_ENABLED=FALSE \
    MBA_STORAGE_DIR=/var/lib/basketiq \
    MBA_SEED_DIR=/opt/basketiq-seed \
    R_USER_CACHE_DIR=/tmp/basketiq-cache \
    PORT=10000

RUN apt-get update && apt-get install -y --no-install-recommends \
    ca-certificates cmake curl gcc g++ gfortran libblas-dev libcairo2-dev libcurl4-openssl-dev \
    libfontconfig1-dev libfreetype6-dev libfribidi-dev libglpk-dev libharfbuzz-dev libicu-dev \
    libjpeg-dev liblapack-dev libpng-dev libssl-dev libtiff-dev libxml2-dev make pkg-config tini util-linux \
    && rm -rf /var/lib/apt/lists/* \
    && groupadd --system basketiq \
    && useradd --system --gid basketiq --home-dir /home/basketiq --create-home basketiq

WORKDIR /app
COPY DESCRIPTION renv.lock global.R ./
COPY config/ config/
COPY R/ R/
COPY deploy/install.R deploy/install.R
COPY deploy/vendor/ deploy/vendor/
RUN Rscript --vanilla deploy/install.R

COPY app.R ./
COPY modules/ modules/
COPY www/ www/
COPY deploy/entrypoint.sh deploy/serve.R deploy/storage.R deploy/
COPY deploy/seed/ /opt/basketiq-seed/
RUN chmod 0755 deploy/entrypoint.sh \
    && install -d -o basketiq -g basketiq /var/lib/basketiq /tmp/basketiq-cache

EXPOSE 10000
ENTRYPOINT ["/usr/bin/tini", "-g", "--", "/app/deploy/entrypoint.sh"]
CMD ["Rscript", "--vanilla", "deploy/serve.R"]
