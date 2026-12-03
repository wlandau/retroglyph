#!/usr/bin/env bash
# Reproduce the Linux stall: run the simulation replay one tool at a time and
# report how long each takes. On a healthy system every tool finishes in a
# few seconds. On ubuntu-26.04 the GitHub runner stalled in "distill".
#
#   bash .devcontainer/repro.sh            # all four tools
#   bash .devcontainer/repro.sh distill    # quantize + label, then distill
set -uo pipefail
cd "$(dirname "$0")/.."
Rscript - "${1:-all}" <<'EOF'
library(retroglyph)
target <- commandArgs(trailingOnly = TRUE)[1]
image <- system.file("simulation.png", package = "retroglyph")
agent <- retro_agent(retro_chat_mock())
agent$register(image)
tools <- agent$chat$get_tools()
script <- retroglyph:::retro_chat_replay_simulation_script
args <- list(quantize = list(), label = list(), distill = script$distill, data = script$data)
order <- if (target == "all") names(args) else names(args)[seq_len(match(target, names(args)))]
for (name in order) {
  cat(sprintf("%-9s ... ", name)); flush(stdout())
  t <- system.time(invisible(do.call(tools[[name]], args[[name]])))
  cat(sprintf("%8.2f s\n", t[["elapsed"]])); flush(stdout())
}
EOF
