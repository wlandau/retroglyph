test_that("retro_image_png() converts JPEG to PNG", {
  input <- system.file("images", "building.jpg", package = "magick")
  skip_if(input == "", "magick sample JPEG not available")
  output <- tempfile(fileext = ".png")
  on.exit(unlink(output))
  retro_image_png(input = input, output = output)
  expect_true(file.exists(output))
  info <- magick::image_info(magick::image_read(output))
  expect_equal(info$format, "PNG")
})

test_that("retro_image_png() rasterizes SVG to PNG", {
  svg <- paste0(
    "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"30\">",
    "<rect width=\"40\" height=\"30\" fill=\"#3030a0\"/></svg>"
  )
  input <- tempfile(fileext = ".svg")
  output <- tempfile(fileext = ".png")
  on.exit(unlink(c(input, output)))
  writeLines(svg, input)
  retro_image_png(input = input, output = output)
  info <- magick::image_info(magick::image_read(output))
  expect_equal(info$format, "PNG")
  # The blue fill should dominate the rasterized output.
  counts <- retro_color_count(output, c("#3030a0", "#000000"))
  expect_true(counts[1L] > counts[2L])
})

test_that("retro_image_png() preserves a non-white background", {
  # A blue rect on a solid black background must stay black-dominant: the
  # conversion never forces a white (or any) background.
  svg <- paste0(
    "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"30\">",
    "<rect width=\"40\" height=\"30\" fill=\"#000000\"/>",
    "<rect x=\"0\" y=\"0\" width=\"8\" height=\"30\" fill=\"#3030a0\"/></svg>"
  )
  input <- tempfile(fileext = ".svg")
  output <- tempfile(fileext = ".png")
  on.exit(unlink(c(input, output)))
  writeLines(svg, input)
  retro_image_png(input = input, output = output)
  counts <- retro_color_count(output, c("#000000", "#3030a0"))
  expect_true(counts[1L] > counts[2L])
})

test_that("retro_image_png() validates its arguments", {
  output <- tempfile(fileext = ".png")
  expect_error(
    retro_image_png(input = c("a.png", "b.png"), output = output),
    "input must be a single string"
  )
  expect_error(
    retro_image_png(input = tempfile(fileext = ".png"), output = output),
    "input must exist"
  )
})

test_that("retro_svg_width_inches() converts CSS units to inches", {
  svg_file <- function(attributes) {
    file <- tempfile(fileext = ".svg")
    writeLines(
      paste0(
        "<svg xmlns=\"http://www.w3.org/2000/svg\" ",
        attributes,
        "><rect width=\"10\" height=\"10\"/></svg>"
      ),
      file
    )
    file
  }
  files <- c(
    px = svg_file("width=\"96px\""),
    bare = svg_file("width=\"96\""),
    pt = svg_file("width=\"72pt\""),
    inch = svg_file("width='1in'"),
    cm = svg_file("width=\"2.54cm\"")
  )
  on.exit(unlink(files))
  for (file in files) {
    expect_equal(retro_svg_width_inches(file), 1)
  }
})

test_that("retro_svg_width_inches() falls back to the viewBox width", {
  percent <- tempfile(fileext = ".svg")
  missing <- tempfile(fileext = ".svg")
  on.exit(unlink(c(percent, missing)))
  writeLines(
    paste0(
      "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100%\" ",
      "viewBox=\"0 0 192 96\"><rect width=\"10\" height=\"10\"/></svg>"
    ),
    percent
  )
  writeLines(
    paste0(
      "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0,0,48,96\">",
      "<rect width=\"10\" height=\"10\"/></svg>"
    ),
    missing
  )
  expect_equal(retro_svg_width_inches(percent), 2)
  expect_equal(retro_svg_width_inches(missing), 0.5)
})

test_that("retro_svg_width_inches() returns NA without a usable size", {
  no_size <- tempfile(fileext = ".svg")
  no_root <- tempfile(fileext = ".svg")
  on.exit(unlink(c(no_size, no_root)))
  writeLines(
    paste0(
      "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10em\">",
      "<rect width=\"10\" height=\"10\"/></svg>"
    ),
    no_size
  )
  writeLines("not an svg file", no_root)
  expect_true(is.na(retro_svg_width_inches(no_size)))
  expect_true(is.na(retro_svg_width_inches(no_root)))
})

test_that("retro_image_read() lets rsvg pick the size when it is unknown", {
  input <- tempfile(fileext = ".svg")
  on.exit(unlink(input))
  writeLines(
    paste0(
      "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10em\" ",
      "height=\"5em\"><rect width=\"100%\" height=\"100%\" ",
      "fill=\"#3030a0\"/></svg>"
    ),
    input
  )
  image <- retro_image_read(input)
  expect_s3_class(image, "magick-image")
  expect_gt(magick::image_info(image)$width, 0)
})

test_that("retro_image_read() scales SVG with density", {
  input <- tempfile(fileext = ".svg")
  on.exit(unlink(input))
  writeLines(
    paste0(
      "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"1in\" ",
      "height=\"0.5in\"><rect width=\"100%\" height=\"100%\" ",
      "fill=\"#3030a0\"/></svg>"
    ),
    input
  )
  expect_equal(magick::image_info(retro_image_read(input, 300))$width, 300)
  expect_equal(magick::image_info(retro_image_read(input, 100))$width, 100)
})
