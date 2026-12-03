# Changelog

## retroglyph 0.0.12

- The quantize tool now reduces the image to 256 colors in the `sRGB`
  colorspace instead of `magick`’s default linear `"rgb"`. On some
  `ImageMagick` builds, such as 6.9.13.25 on RHEL 9 (for example on
  Posit Connect), the default turned a colored figure almost entirely
  gray, so the blue and orange curves of `simulation.png` were lost.
  `sRGB` is the colorspace the pixel values are stored in, so quantizing
  there skips the conversion to linear light and back, which is the step
  suspected of causing the problem. The tool still keeps 256 colors.

## retroglyph 0.0.11

- Fix a severe slowdown with `ImageMagick` 7 (for example on Ubuntu
  26.04), where reconstructing a single figure could take hours instead
  of seconds. The line-width measurement in the distill and data tools
  thins each line to a skeleton with
  [`magick::image_morphology()`](https://docs.ropensci.org/magick/reference/morphology.html),
  and asked for `iterations = -1`, meaning “until nothing changes”.
  `ImageMagick` 6 stops as soon as the image stops changing, but
  `ImageMagick` 7 runs far more passes after that. The thinning now runs
  a fixed 50 passes, which is far more than a line needs to reach its
  skeleton, so results are unchanged.
- SVG uploads are now rasterized with `librsvg` through the `rsvg`
  package
  ([`magick::image_read_svg()`](https://docs.ropensci.org/magick/reference/editing.html))
  rather than through `ImageMagick`’s own SVG delegate. The Debian and
  Ubuntu builds of `ImageMagick` are not linked against `librsvg`, so on
  those systems SVG input used a lower-quality fallback renderer and
  `magick` warned about it. Rasterization still runs at 300 dots per
  inch.

## retroglyph 0.0.10

- Breaking change: the event indicator column of the reconstructed
  survival data (`retro_agent_class$data()` and the `data.csv` download
  in
  [`retro_app()`](https://wlandau.github.io/retroglyph/reference/retro_app.md))
  is now called `event` instead of `status`. It is still `1` for an
  event and `0` for censoring. The new name says what the column means
  and matches the patient-level data in `retrogroup`. Code that reads
  `$status` or fits `Surv(time, status)` on the reconstructed data
  should use `event` instead.
- A full risk table is no longer required
  ([\#2](https://github.com/wlandau/retroglyph/issues/2)). `retroglyph`
  now asks only for at least one number at risk per data series, read
  off the figure or supplied by the user, mixing the two freely. The
  numbers at risk are `(count, series, time)` readings and no shape is
  special-cased, so each series’ total number of patients, a starting
  and ending sample size, or differing time points across series are all
  ordinary input. This needed no change to the reconstruction itself,
  only to the prompting and documentation that had described a risk
  table as mandatory.
- `retro_agent_class$compare()` and `$export()` accept
  `data = "censoring"`, and
  [`retro_app()`](https://wlandau.github.io/retroglyph/reference/retro_app.md)
  offers it as a third choice alongside the reconstructed survival data
  and the recaptured pixel trace
  ([\#3](https://github.com/wlandau/retroglyph/issues/3)). It refits the
  same Kaplan-Meier curves as `data = "survival"` but draws them one
  pixel wide with a vertical tick mark at every reconstructed censoring
  time. The tick is scaled to about 2% of the image height, never under
  5 pixels, so it stays visible on figures of any size: a fixed pixel
  length that reads well on a small figure disappears on a large one.
  The thinning is what makes the ticks checkable: a tick no taller than
  the line it crosses disappears inside a line dilated to the source
  figure’s own line width, so the existing view cannot show whether the
  reconstructed censoring times agree with the ones in the source image.

## retroglyph 0.0.9

CRAN release: 2026-10-14

- `retro_color_rgb()` and `retro_color_rgba()` now parse each color with
  [`grDevices::col2rgb()`](https://rdrr.io/r/grDevices/col2rgb.html) and
  re-format it with
  [`grDevices::rgb()`](https://rdrr.io/r/grDevices/rgb.html), instead of
  slicing and concatenating the string.
  [`magick::image_raster()`](https://docs.ropensci.org/magick/reference/editing.html)
  returns color specifications rather than guaranteed hex, and for a
  fully transparent pixel it returns the name `"transparent"`, which the
  old string handling turned into the invalid `"transpa"` and
  `"transpaff"`. The 0.0.8 fix addressed this by flattening at the entry
  point, but several internal steps build images from character matrices
  and never pass through `retro_image_png()`, so the error persisted on
  platforms whose `ImageMagick` build retains an alpha channel. Fixing
  the helpers themselves covers every path. Output is unchanged for hex
  input.
- Clarify in `retro_image_png()` that flattening onto white is what
  makes a partially transparent source image tractable: the blend a
  reader sees is the color to digitize, so compositing is not
  interchangeable with discarding the alpha channel.

## retroglyph 0.0.8

- `retro_image_png()` now flattens the source image onto an opaque white
  background, and `retro_agent_class$register()` routes every format
  through it instead of copying PNG files verbatim.
  [`magick::image_raster()`](https://docs.ropensci.org/magick/reference/editing.html)
  reports a fully transparent pixel as the color name `"transparent"`
  rather than as hex, which `retro_color_rgb()` truncated to `"transpa"`
  and `retro_color_rgba()` extended to `"transpaff"`, both invalid color
  names that stopped the pipeline. Removing the alpha channel once at
  the entry point means no later step encounters a non-hex pixel value.

## retroglyph 0.0.7

- Collapse tool call cards in
  [`retro_app()`](https://wlandau.github.io/retroglyph/reference/retro_app.md)
  by default instead of expanding them.
- Top-align and left-align the Step 2 greeting in
  [`retro_app()`](https://wlandau.github.io/retroglyph/reference/retro_app.md)
  instead of centering it vertically.

## retroglyph 0.0.6

- Fix the cancel button in
  [`retro_app()`](https://wlandau.github.io/retroglyph/reference/retro_app.md):
  the chat turn now runs in a
  [`shiny::ExtendedTask`](https://rdrr.io/pkg/shiny/man/ExtendedTask.html),
  so a cancel click can actually reach `stream_controller()` and stop
  the stream instead of being processed only after the response already
  finished. Since the tools now run outside a reactive context, they
  read `state` via
  [`shiny::isolate()`](https://rdrr.io/pkg/shiny/man/isolate.html).
- `retro_chat_replay_simulation()$stream_async()` now returns a promise
  instead of the finished text. A finished string is not a stream, so
  [`retro_app()`](https://wlandau.github.io/retroglyph/reference/retro_app.md)
  rendered the replay as an already-complete message and the stop button
  never appeared.
- Give
  [`retro_app()`](https://wlandau.github.io/retroglyph/reference/retro_app.md)
  a `theme` argument for `bslib` theming, and put a light/dark mode
  toggle in the top right of the main panel.
- Add a preload hint for `shinychat`’s JS and CSS bundle in
  [`retro_app()`](https://wlandau.github.io/retroglyph/reference/retro_app.md),
  so the browser starts fetching it in parallel with other blocking
  `<script>` tags instead of only after they finish, and the greeting
  renders sooner.
- Improve the error messages of the quantize and label tools so the
  model knows when the user forgot to supply a source image.

## retroglyph 0.0.5

move to shinychat 0.5.0.

## retroglyph 0.0.4

- Use a simulated Kaplan-Meier image for examples and tests.
- Reduce content returned from tools, especially `retro_tool_label()`.
  Mostly this is a workaround to avoid
  <https://github.com/tidyverse/ellmer/issues/1136>, but it also
  somewhat declutters the context window.
- Add a `type` argument to `quantiles()` (`"survival"` default, or
  `"incidence"`) controlling how `probabilities` is interpreted, default
  `probabilities` to descending (`c(0.75, 0.5, 0.25)`), and always
  report both `survival` and `incidence` columns in the output, sorted
  chronologically regardless of input order or `type`.
- Add new methods `probabilities()` and `counts()` to the agent class.
- Add
  [`retro_app()`](https://wlandau.github.io/retroglyph/reference/retro_app.md),
  a Shiny app interface for `retroglyph`.

## retroglyph 0.0.3

- Make `retro_data_path()` more robust to poorly classified
  anti-aliasing debris: before choosing a curve’s rightmost pixel, drop
  connected components of the target color smaller than 8 times the line
  width.

## retroglyph 0.0.2

- Document AI Registry and Cyber SAE approvals.

## retroglyph 0.0.1

- First version.
