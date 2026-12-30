FROM rocker/r-ver:4.6.2

RUN /rocker_scripts/setup_R.sh https://packagemanager.posit.co/cran/__linux__/resolute/2026-12-29
RUN echo "\noptions(shiny.port=3838, shiny.host='0.0.0.0')" >> /usr/local/lib/R/etc/Rprofile.site

# system libraries of general use
RUN apt-get update -y && apt-get install -y \
    libcairo2-dev \
    libxt-dev \
    make \
    zlib1g-dev \
    libcurl4-openssl-dev \
    libssl-dev \
    curl \
    git \
    libicu-dev \
    libuv1-dev \
    fonts-dejavu-core \
    && rm -rf /var/lib/apt/lists/*

# pin renv version
ENV RENV_VERSION="1.3.1"
RUN R -q -e "options(warn=2); install.packages('remotes')"
RUN R -q -e "options(warn=2); remotes::install_version('renv', '${RENV_VERSION}')"

# install R dependencies
# do this before copying the app-code, to ensure this layer is cached
WORKDIR /build
COPY SIprecisa/renv.lock /build/renv.lock
RUN R -q -e 'options(warn=2); renv::restore(library = .libPaths())'

# install Quarto, which includes Typst: the pdf report does not need LaTeX.
# Version and checksum are pinned, the same version is used by the CI
ENV QUARTO_VERSION="1.6.37"
ENV QUARTO_SHA256="7ec9346bca871f96fa9d8983f4dde1e659e8103075037daf4f547032315282b3"
RUN curl -fsSL -o /tmp/quarto.deb \
    "https://github.com/quarto-dev/quarto-cli/releases/download/v${QUARTO_VERSION}/quarto-${QUARTO_VERSION}-linux-amd64.deb" \
    && echo "${QUARTO_SHA256}  /tmp/quarto.deb" | sha256sum -c - \
    && dpkg -i /tmp/quarto.deb \
    && rm /tmp/quarto.deb \
    && quarto --version

# install R code
COPY SIprecisa /build/SIprecisa
RUN R CMD INSTALL /build/SIprecisa

# recent Ubuntu images already have a user with the same id
RUN if id ubuntu >/dev/null 2>&1; then userdel -r ubuntu; fi
RUN groupadd -g 1000 shiny && useradd -c 'shiny' -u 1000 -g 1000 -m -d /home/shiny -s /sbin/nologin shiny
USER shiny

EXPOSE 3838

CMD R -e "SIprecisa::run_app()"
