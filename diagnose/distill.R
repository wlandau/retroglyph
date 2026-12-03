# Trace the distill tool on inst/simulation.png. Every call to a retroglyph
# function or a magick image_* function prints a BEGIN line and an END line
# with elapsed seconds, flushed at once. If the process stalls or is killed,
# the last BEGIN without a matching END names the call that stalls.
#
# Usage: Rscript diagnose/distill.R [regex of retroglyph functions to trace]
library(retroglyph)
t0 <- proc.time()[["elapsed"]]
.trace <- new.env()
.trace$depth <- 0L
.trace$start <- numeric(0)
log_line <- function(...) {
  cat(
    sprintf("%8.2f ", proc.time()[["elapsed"]] - t0),
    strrep("  ", .trace$depth), ..., "\n", sep = ""
  )
  flush(stdout())
}
begin <- function(label) {
  log_line("BEGIN ", label)
  .trace$depth <- .trace$depth + 1L
  .trace$start <- c(.trace$start, proc.time()[["elapsed"]])
}
end <- function(label) {
  n <- length(.trace$start)
  took <- proc.time()[["elapsed"]] - .trace$start[n]
  .trace$start <- .trace$start[-n]
  .trace$depth <- .trace$depth - 1L
  log_line("END   ", label, sprintf("  (%.2f s)", took))
}
# Replace each function with a wrapper that calls the original. trace()
# would be simpler, but its exit hook is lost in any function that calls
# on.exit() without add = TRUE.
trace_all <- function(ns, pattern, skip = character(0)) {
  env <- asNamespace(ns)
  names <- ls(env, all.names = TRUE)
  names <- names[grepl(pattern, names) & !names %in% skip]
  for (name in names) {
    original <- get(name, envir = env)
    if (!is.function(original) || is.primitive(original)) next
    wrapper <- local({
      label <- paste0(ns, "::", name)
      original <- original
      function(...) {
        begin(label)
        on.exit(end(label))
        original(...)
      }
    })
    unlockBinding(name, env)
    assign(name, wrapper, envir = env)
    lockBinding(name, env)
    attached <- paste0("package:", ns)
    if (attached %in% search()) {
      pkg <- as.environment(attached)
      if (exists(name, envir = pkg, inherits = FALSE)) {
        unlockBinding(name, pkg)
        assign(name, wrapper, envir = pkg)
        lockBinding(name, pkg)
      }
    }
  }
}

args <- commandArgs(trailingOnly = TRUE)
pattern <- if (length(args)) args[1] else "^retro_"

image <- system.file("simulation.png", package = "retroglyph")
print(magick::magick_config()[c("version", "threads")])

# Set up state with the earlier tools, untraced and quiet.
agent <- retro_agent(retro_chat_mock())
agent$register(image)
tools <- agent$chat$get_tools()
invisible(do.call(tools[["quantize"]], list()))
invisible(do.call(tools[["label"]], list()))
log_line("setup done")

trace_all("retroglyph", pattern, skip = c("retro_agent_class", "retro_chat_replay_simulation_class"))
trace_all("magick", "^image_")

script <- retroglyph:::retro_chat_replay_simulation_script
invisible(do.call(tools[["distill"]], script$distill))
log_line("distill done")
