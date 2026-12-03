#' @title Convert an image to PNG
#' @keywords internal
#' @noRd
#' @description Read an image in any format that `magick` supports (such as
#'   SVG or JPEG) and write it out as an opaque PNG raster. Pixels and
#'   colors pass through unchanged, so an opaque background is never
#'   altered. Transparency is the one exception: it is flattened onto
#'   white.
#' @details Downstream image functions in this package operate on PNG
#'   rasters. This helper normalizes an arbitrary source image to PNG at
#'   the entry point of the pipeline. For vector inputs (such as SVG), the
#'   `density` argument controls the rasterization resolution; it has no
#'   effect on inputs that are already rasters.
#'
#'   Flattening is what makes a partially transparent source image
#'   reconstructable. A curve drawn at partial opacity - common where
#'   confidence bands or overplotted series are involved - is a blend of
#'   the curve color and whatever sits behind it, and the blend is the
#'   color a reader actually sees. Compositing onto white records that
#'   blend. Merely dropping the alpha channel instead would record the
#'   undiluted curve color, which never appeared in the figure, and the
#'   color-keyed series matching in [retro_do_distill()] would key off a
#'   value that is not there. Flattening also gives a fully transparent
#'   pixel the same value as the white background it is drawn over, so
#'   background detection counts it as background rather than as a
#'   distinct curve color.
#'
#'   [retro_color_opaque()] then removes the alpha channel that
#'   `magick::image_background()` leaves behind, so that no later
#'   quantization step has to care whether the channel is present. That
#'   function documents the `ImageMagick` behavior that makes this
#'   necessary.
#' @return `NULL` (invisibly). Called for its side effect of writing
#'   an image file.
#' @param input Character scalar, path to the source image file.
#' @param output Character scalar, path where the PNG image will be written.
#' @param density Numeric scalar, resolution in dots per inch used to
#'   rasterize vector inputs such as SVG. Ignored for raster inputs.
#' @examples
#'   input <- system.file("simulation.png", package = "retroglyph")
#'   output <- tempfile(fileext = ".png")
#'   retroglyph:::retro_image_png(input = input, output = output)
retro_image_png <- function(input, output, density = 300) {
  stopifnot(
    "input must be a single string" = is.character(input) &&
      length(input) == 1L,
    "input must exist" = file.exists(input),
    "output must be a single string" = is.character(output) &&
      length(output) == 1L
  )
  retro_image_read(input = input, density = density) |>
    magick::image_background("white", flatten = TRUE) |>
    retro_color_opaque() |>
    magick::image_write(path = output, format = "png")
  invisible(NULL)
}

#' @title Read an image, rasterizing SVG with `rsvg`
#' @keywords internal
#' @noRd
#' @description Read an image into `magick`. SVG files go through
#'   `librsvg` (via [magick::image_read_svg()]) rather than through
#'   `ImageMagick`'s own SVG delegate. Many `ImageMagick` builds, including
#'   the Debian and Ubuntu packages, are not linked against `librsvg`, and
#'   their fallback renderer is lower quality and makes `magick` warn.
#' @details `rsvg` sizes its output in pixels, not dots per inch, and its
#'   own reading of the intrinsic size does not convert physical units
#'   consistently. So the width is read here from the root `<svg>`
#'   element and converted to inches with the CSS rules (`px` and bare
#'   numbers are 1/96 inch, `pt` 1/72, `pc` 1/6, plus `in`, `cm`, `mm`),
#'   then multiplied by `density`. That matches the pixel size that
#'   `magick::image_read(density = density)` gives. If the width is
#'   missing or relative (`%`, `em`), the `viewBox` width in CSS pixels
#'   is used instead, and failing that, whatever size `rsvg` picks.
#' @return A `magick-image` object.
#' @param input Character scalar, path to the source image file.
#' @param density Numeric scalar, resolution in dots per inch used to
#'   rasterize SVG inputs. Ignored for raster inputs.
retro_image_read <- function(input, density = 300) {
  if (!grepl("\\.svgz?$", tolower(input))) {
    return(magick::image_read(input, density = density))
  }
  inches <- retro_svg_width_inches(input)
  if (is.na(inches)) {
    return(magick::image_read_svg(input))
  }
  width <- max(1L, round(inches * density))
  magick::image_read_svg(input, width = width)
}

retro_svg_width_inches <- function(input) {
  text <- paste(readLines(gzfile(input), warn = FALSE), collapse = " ")
  root <- regmatches(text, regexpr("<svg\\b[^>]*>", text))
  if (!length(root)) {
    return(NA_real_)
  }
  attribute <- function(name) {
    pattern <- paste0("\\s", name, "\\s*=\\s*[\"']([^\"']*)[\"']")
    match <- regmatches(root, regexec(pattern, root))[[1L]]
    if (length(match)) trimws(match[2L]) else NA_character_
  }
  per_inch <- c(px = 96, pt = 72, pc = 6, `in` = 1, cm = 2.54, mm = 25.4)
  width <- attribute("width")
  parts <- regmatches(
    width,
    regexec("^([0-9.eE+-]+)\\s*([a-zA-Z]*)$", width)
  )[[1L]]
  if (length(parts)) {
    unit <- if (nzchar(parts[3L])) tolower(parts[3L]) else "px"
    value <- suppressWarnings(as.numeric(parts[2L]))
    if (unit %in% names(per_inch) && !is.na(value) && value > 0) {
      return(value / per_inch[[unit]])
    }
  }
  box <- suppressWarnings(
    as.numeric(strsplit(trimws(attribute("viewBox")), "[\\s,]+", perl = TRUE)[[
      1L
    ]])
  )
  if (length(box) == 4L && !anyNA(box) && box[3L] > 0) {
    return(box[3L] / 96)
  }
  NA_real_
}
