#!/usr/bin/env bash
# Helpers for the debug-ssh.yaml session. Run from the repository root.
#   debug/session.sh <command>
set -u

replay_r='
library(retroglyph)
image <- system.file("simulation.png", package = "retroglyph")
agent <- retro_agent(retro_chat_mock())
agent$register(image)
tools <- agent$chat$get_tools()
script <- retroglyph:::retro_chat_replay_simulation_script
args <- list(quantize = list(), label = list(), distill = script$distill, data = script$data)
run <- function(name) {
  t <- system.time(invisible(do.call(tools[[name]], args[[name]])))
  cat(sprintf("%-9s %8.2f s\n", name, t[["elapsed"]]))
}
'

case "${1:-help}" in
  info)
    # Versions of everything that changed between ubuntu-24.04 and 26.04.
    lsb_release -ds; nproc
    Rscript -e 'print(magick::magick_config()[c("version","threads","fftw")]); print(tesseract::tesseract_info()$version); print(La_library()); print(packageVersion("ellmer"))'
    ;;
  replay)
    # The full replay, one tool at a time, with timings.
    Rscript -e "$replay_r"'for (name in names(args)) run(name)'
    ;;
  setup)
    # Run quantize and label, then open R with state ready for distill:
    #   run("distill")                     # time it
    #   Rprof("p.out"); run("distill"); Rprof(NULL); summaryRprof("p.out")
    #   debugonce(retroglyph:::retro_panel_line_pad); run("distill")
    profile=$(mktemp)
    printf '%s\nrun("quantize"); run("label")\ncat("\\nState is ready. Try run(\\"distill\\").\\n")\n' "$replay_r" > "$profile"
    R_PROFILE_USER="$profile" R --no-save --quiet
    ;;
  stack)
    # Native and R call stacks of a running R process, e.g. a stalled one
    # in another tmate window (Ctrl-b c for a new window, Ctrl-b n to switch).
    pid="${2:-$(pgrep -n -f 'exec/R')}"
    [ -z "$pid" ] && { echo "No R process found."; exit 1; }
    echo "=== process $pid"; ps -o pid,stat,etime,time,rss,cmd -p "$pid"
    sudo gdb -p "$pid" -batch -ex "thread apply all bt 40" 2>/dev/null | grep -E "^#|^Thread"
    ;;
  syscalls)
    # What a running R process is doing at the system level (Ctrl-c to stop).
    pid="${2:-$(pgrep -n -f 'exec/R')}"
    sudo strace -f -tt -p "$pid" 2>&1 | head -200
    ;;
  check)
    # The same R CMD check as check.yaml.
    Rscript -e 'rcmdcheck::rcmdcheck(args = c("--no-manual", "--as-cran"), build_args = "--no-manual", error_on = "never")'
    ;;
  test)
    # Run test files matching a pattern, with the slowest tests listed.
    Rscript -e "testthat::test_local(filter = '${2:-.}', reporter = testthat::SlowReporter\$new(), load_package = 'installed')"
    ;;
  reinstall)
    # Reinstall after editing package code in the session.
    R CMD INSTALL --no-docs --no-multiarch .
    ;;
  done)
    # End the session and let the job finish. The tmate action stops
    # waiting as soon as a file named "continue" exists in the workspace.
    touch "${GITHUB_WORKSPACE:-.}/continue"
    echo "Ending the session."
    ;;
  *)
    sed -n '2,3p' "$0"
    grep -E '^  [a-z]+\)' "$0" | sed 's/)//'
    ;;
esac
