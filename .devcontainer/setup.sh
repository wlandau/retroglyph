#!/usr/bin/env bash
# Install retroglyph's R dependencies and the package itself, the way
# r-lib/actions/setup-r-dependencies does on the CI runner.
set -euo pipefail
cd "$(dirname "$0")/.."
Rscript -e 'pak::local_install_dev_deps(upgrade = FALSE); pak::pkg_install(c("rcmdcheck", "testthat", "local::."))'
Rscript -e 'cat("ImageMagick", format(magick::magick_config()$version), "| Tesseract", tesseract::tesseract_info()$version, "| R", format(getRversion()), "\n")'
echo "Ready. See .devcontainer/README.md for how to reproduce the stall."
