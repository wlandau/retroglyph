# Reproducing the ubuntu-26.04 stall in a codespace

This dev container matches the `ubuntu-latest` GitHub Actions runner where
the Linux checks stall: Ubuntu 26.04, ImageMagick 7.1 and Tesseract 5.5
from apt, R 4.6.2 from Posit's binaries, and R packages from Posit's 26.04
binary repository.

## Start

```sh
gh codespace create -R wlandau/retroglyph -b codespace
gh codespace ssh            # or open it in the browser / VS Code
```

The first build takes several minutes (the image, then the R packages in
`setup.sh`). It ends by printing the ImageMagick, Tesseract and R versions.
Expect ImageMagick 7.1.x and Tesseract 5.5.x.

## Reproduce

```sh
bash .devcontainer/repro.sh          # times quantize, label, distill, data
```

On a healthy system each tool takes a few seconds. On the runner, `distill`
never finished. If it hangs here too, you have reproduced it locally.

The same thing as a package test:

```sh
Rscript -e 'testthat::test_file("tests/testthat/test-retro_chat_replay_simulation.R", package = "retroglyph", load_package = "installed")'
```

## Find where it is stuck

Start the repro in one terminal. When it hangs, in a second terminal:

```sh
pid=$(pgrep -n -f 'exec/R')
sudo gdb -p "$pid" -batch -ex 'thread apply all bt 40'    # native stack
sudo strace -f -tt -p "$pid" 2>&1 | head -100            # system calls
```

Or work interactively in R:

```r
library(retroglyph)
# ... set up as in repro.sh, then:
Rprof("p.out"); do.call(tools[["distill"]], args[["distill"]]); Rprof(NULL)
summaryRprof("p.out")
debugonce(retroglyph:::retro_panel_line_pad)
```

## Iterating on a fix

Edit the package code, then `R CMD INSTALL .` and rerun `repro.sh`.

## Compare with 24.04

To check the same code on the old stack, change `FROM ubuntu:26.04` to
`FROM ubuntu:24.04` and the R download path from `ubuntu-2604` to
`ubuntu-2404` in `.devcontainer/Dockerfile`, and the package repository from
`resolute` to `noble`, then rebuild the container. That brings back
ImageMagick 6.9 and Tesseract 5.3.

## Cost

A codespace bills while it runs. Stop it when you're done:

```sh
gh codespace stop
```
