library(retroglyph)
ns <- asNamespace("retroglyph")
for (name in ls(ns, pattern = "^retro_")) assign(name, get(name, ns))

step <- function(label, expr) {
  cat(sprintf("%-32s ... ", label)); flush(stdout())
  t <- system.time(value <- force(expr))
  cat(sprintf("%8.2f s\n", t[["elapsed"]])); flush(stdout())
  invisible(value)
}

# Set up state, as the replay does before distill
image <- system.file("simulation.png", package = "retroglyph")
agent <- retro_agent(retro_chat_mock())
tools <- agent$chat$get_tools()
step("register", agent$register(image))
step("quantize tool", invisible(do.call(tools[["quantize"]], list())))
step("label tool", invisible(do.call(tools[["label"]], list())))

input <- agent$state$image_quantized
data_label <- agent$state$data_label
args <- retro_chat_replay_simulation_script$distill

# retro_do_distill(), step by step
calibration <- step("calibrate", retro_data_calibrate(
  x_label = args$x_label, x_value = args$x_value,
  y_label = args$y_label, y_value = args$y_value,
  data_label = data_label
))
x_axis <- calibration$x_axis
y_axis <- calibration$y_axis

# retro_data_panel(), unrolled
foreground <- step("panel: foreground mask",
  retro_components_foreground_mask(magick::image_read(input)))
anchor <- retro_panel_anchor(x_axis, y_axis)
band_width <- retro_panel_band(x_axis, y_axis, window = 4)
median_height <- retro_panel_median_height(x_axis, y_axis)
y_pos <- step("panel: y axis", retro_panel_position_y_axis(
  foreground = foreground, anchor = anchor, band_width = band_width,
  input = input, median_height = median_height
))
x_pos <- step("panel: x axis", retro_panel_position_x_axis(
  foreground = foreground, anchor = anchor, band_width = band_width,
  input = input, median_height = median_height
))
x1 <- max(min(x_pos$endpoints$x), min(y_pos$endpoints$x))
y2 <- min(max(x_pos$endpoints$y), max(y_pos$endpoints$y))
x2 <- max(x_pos$endpoints$x)
y1 <- min(y_pos$endpoints$y)
outward_margin <- max(y_pos$pad, x_pos$pad)
top <- step("panel: top border", retro_panel_position_top(
  foreground = foreground, x1 = x1, x2 = x2, y1 = y1,
  band_width = band_width, input = input, median_height = median_height,
  outward_margin = outward_margin
))
right <- step("panel: right border", retro_panel_position_right(
  foreground = foreground, x2 = x2, y1 = y1, y2 = y2,
  band_width = band_width, input = input, median_height = median_height,
  outward_margin = outward_margin
))
panel <- tibble::tibble(
  x1 = x1, x2 = right$x2, y1 = top$y1, y2 = y2,
  pad_x1 = y_pos$pad, pad_x2 = right$pad_x2,
  pad_y1 = top$pad_y1, pad_y2 = -x_pos$pad
)
print(panel)

output_panel <- tempfile(fileext = ".png")
output_classified <- tempfile(fileext = ".png")
output_clean <- tempfile(fileext = ".png")
step("mask to panel", retro_image_mask(
  input = input, output = output_panel,
  x1 = panel$x1 + panel$pad_x1, x2 = panel$x2 + panel$pad_x2,
  y1 = panel$y1 + panel$pad_y1, y2 = panel$y2 + panel$pad_y2,
  mask = TRUE, initial = FALSE
))
step("classify colors", retro_image_classify(
  input = output_panel, output = output_classified,
  background = args$background, garbage = character(0L),
  series = args$series
))
step("clean", retro_image_clean(
  input = output_classified, output = output_clean, panel = panel
))
counts <- step("count pixels",
  retro_color_count(output_clean, retro_color_rgb(args$series)))
print(counts)