# Ubuntu 26.04 with ImageMagick 7, Tesseract 5.5 and R 4.6.2: the same stack
# as the ubuntu-latest GitHub Actions runner where the Linux checks stall.
FROM ubuntu:26.04

ARG R_VERSION=4.6.2
ENV DEBIAN_FRONTEND=noninteractive \
    TZ=UTC \
    LANG=C.UTF-8 \
    NOT_CRAN=true

# R from Posit's prebuilt binaries, the same builds r-lib/actions/setup-r uses.
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      ca-certificates curl gdebi-core git sudo \
      gdb strace htop time \
 && curl -fsSL -o /tmp/r.deb \
      "https://cdn.posit.co/r/ubuntu-2604/pkgs/r-${R_VERSION}_1_amd64.deb" \
 && gdebi -n /tmp/r.deb \
 && rm /tmp/r.deb \
 && ln -s "/opt/R/${R_VERSION}/bin/R" /usr/local/bin/R \
 && ln -s "/opt/R/${R_VERSION}/bin/Rscript" /usr/local/bin/Rscript \
 && rm -rf /var/lib/apt/lists/*

# System libraries for the package's dependencies, from apt, as on the
# runner: ImageMagick 7 (libmagick++-dev), Tesseract 5.5, Leptonica, librsvg.
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      libmagick++-dev gsfonts \
      libtesseract-dev libleptonica-dev tesseract-ocr-eng \
      librsvg2-dev libpoppler-cpp-dev libglpk-dev libxml2-dev \
      libcurl4-openssl-dev libssl-dev libfontconfig1-dev libfreetype-dev \
      libharfbuzz-dev libfribidi-dev libpng-dev libjpeg-dev libtiff-dev \
      libwebp-dev pandoc \
 && rm -rf /var/lib/apt/lists/*

# Binary R packages built for 26.04 ("resolute"), as the runner gets them.
RUN echo 'options(repos = c(CRAN = "https://packagemanager.posit.co/cran/__linux__/resolute/latest"), HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(), paste(getRversion(), R.version$platform, R.version$arch, R.version$os)), Ncpus = 4L)' \
      >> "/opt/R/${R_VERSION}/lib/R/etc/Rprofile.site" \
 && Rscript -e 'install.packages("pak")'
