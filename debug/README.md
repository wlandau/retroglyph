# Debugging on a GitHub Actions runner over SSH

`.github/workflows/debug-ssh.yaml` starts a runner, installs R, retroglyph
and its dependencies exactly as `check.yaml` does, then opens a
[tmate](https://tmate.io) session you can SSH into.

## Start a session

Every push to the `debug-ssh` branch opens a session on `ubuntu-latest` for
up to 90 minutes. A new push cancels the open session and starts a fresh one.

```sh
git push origin debug-ssh                       # or, with nothing to change:
git commit --allow-empty -m "new session" && git push origin debug-ssh
gh run watch                                    # follow it
```

To use `ubuntu-24.04` or a different time limit, change the
`'ubuntu-latest'` and `'90'` defaults in `.github/workflows/debug-ssh.yaml`
and push.

Setup takes about 2 minutes. Then open the run's "Open SSH session" step
in the browser, or run `gh run view --log` once it prints. It shows a line
like:

```
SSH: ssh AbCdEf123@nyc1.tmate.io
```

Paste that into a terminal. Only the SSH keys on the GitHub account that
started the run are accepted, so the address in the log is not enough for
anyone else to get in.

## Inside the session

You start in the repository with `R_LIBS_USER` and the thread variables set.

```sh
debug/session.sh info       # ImageMagick, Tesseract, BLAS, ellmer versions
debug/session.sh replay     # time each replay tool: quantize, label, distill, data
debug/session.sh setup      # R prompt with quantize + label done; then run("distill")
debug/session.sh stack      # native + R stack of the newest R process (gdb)
debug/session.sh syscalls   # strace of the newest R process
debug/session.sh test distill   # test files matching a pattern, slowest listed
debug/session.sh check      # the same R CMD check as CI
debug/session.sh reinstall  # after editing package code here
debug/session.sh done       # end the session and let the job finish
```

tmate is tmux, so `Ctrl-b c` opens a second window and `Ctrl-b n` switches
between them. That is the way to catch a stall: start `debug/session.sh
replay` in one window, and when it hangs run `debug/session.sh stack` in the
other.

## Ending

Run `debug/session.sh done`, or cancel the run (`gh run cancel`). The
session also ends on its own after the `minutes` input. The runner bills
for every minute it stays open.
