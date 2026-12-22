# Tests for the SNIC image limits (Issue #145): header reading, the pixel
# budget, the capped reader and its use in generate_puzzle()

# ============================================================================
# Helpers
# ============================================================================

read_image_header <- function(image_path) {
  parse_image_header(readBin(image_path, "raw", n = file.size(image_path)))
}

write_test_bytes <- function(bytes, fileext) {
  file_path <- tempfile(fileext = fileext)
  writeBin(bytes, file_path)
  file_path
}

big_endian_32 <- function(value) {
  as.raw(c(value %/% 2^24, (value %/% 2^16) %% 256, (value %/% 2^8) %% 256, value %% 256))
}
big_endian_16 <- function(value) as.raw(c(value %/% 256, value %% 256))
little_endian_16 <- function(value) as.raw(c(value %% 256, value %/% 256))
little_endian_32 <- function(value) {
  if (value < 0) value <- value + 2^32
  as.raw(c(value %% 256, (value %/% 2^8) %% 256, (value %/% 2^16) %% 256, value %/% 2^24))
}

# A JPEG start, frame header and first scan header, and no image data
jpeg_header_bytes <- function(frame_marker, width, height, components = 3,
                              scan_components = components, precision = 8) {
  frame <- c(as.raw(c(0xFF, frame_marker)), big_endian_16(8 + 3 * components),
             as.raw(precision), big_endian_16(height), big_endian_16(width),
             as.raw(components), as.raw(rbind(seq_len(components), 0x11, 0)))
  scan <- c(as.raw(c(0xFF, 0xDA)), big_endian_16(6 + 2 * scan_components),
            as.raw(scan_components), as.raw(rbind(seq_len(scan_components), 0)),
            as.raw(c(0, 63, 0)))
  c(as.raw(c(0xFF, 0xD8)), frame, scan)
}

# A PNG signature and IHDR chunk with the given size, and no image data
png_header_bytes <- function(width, height) {
  c(as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A)),
    big_endian_32(13), charToRaw("IHDR"),
    big_endian_32(width), big_endian_32(height),
    as.raw(c(8, 2, 0, 0, 0)), as.raw(c(0, 0, 0, 0)))
}

# CRC-32 of a PNG chunk, in 16-bit halves because bitwXor() works on signed
# 32-bit integers
crc32_of <- function(bytes) {
  xor_32 <- function(a, b) {
    bitwXor(a %/% 65536, b %/% 65536) * 65536 + bitwXor(a %% 65536, b %% 65536)
  }
  crc_table <- vapply(0:255, function(table_index) {
    crc <- table_index
    for (bit in 1:8) crc <- if (crc %% 2 == 1) xor_32(crc %/% 2, 3988292384) else crc %/% 2
    crc
  }, numeric(1))
  crc <- 4294967295
  for (byte_value in as.integer(bytes)) {
    crc <- xor_32(crc_table[[xor_32(crc %% 256, byte_value) + 1]], crc %/% 256)
  }
  xor_32(crc, 4294967295)
}

png_chunk <- function(chunk_type, chunk_data) {
  type_bytes <- charToRaw(chunk_type)
  c(big_endian_32(length(chunk_data)), type_bytes, chunk_data,
    big_endian_32(crc32_of(c(type_bytes, chunk_data))))
}

# A 1 x 1 PNG with the given ancillary chunks before its image data
png_with_chunks <- function(ancillary_chunks) {
  c(as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A)),
    png_chunk("IHDR", c(big_endian_32(1), big_endian_32(1), as.raw(c(8, 2, 0, 0, 0)))),
    unlist(ancillary_chunks),
    png_chunk("IDAT", memCompress(as.raw(c(0, 0x80, 0x40, 0x20)), "gzip")),
    png_chunk("IEND", raw(0)))
}

# Chunk types of a PNG, in order
png_chunk_names <- function(png_bytes) {
  chunk_names <- character()
  position <- 9
  while (position + 11 <= length(png_bytes)) {
    data_length <- sum(as.numeric(png_bytes[position:(position + 3)]) * c(16777216, 65536, 256, 1))
    chunk_names <- c(chunk_names, rawToChar(png_bytes[(position + 4):(position + 7)]))
    position <- position + 12 + data_length
  }
  chunk_names
}

# The PNG without its chunks of the given type
png_without_chunks <- function(png_bytes, chunk_type) {
  kept <- png_bytes[1:8]
  position <- 9
  for (chunk_name in png_chunk_names(png_bytes)) {
    data_length <- sum(as.numeric(png_bytes[position:(position + 3)]) * c(16777216, 65536, 256, 1))
    if (chunk_name != chunk_type) kept <- c(kept, png_bytes[position:(position + 11 + data_length)])
    position <- position + 12 + data_length
  }
  kept
}

write_test_image <- function(format, width = 30, height = 20, color = "steelblue",
                             fileext = paste0(".", format)) {
  file_path <- tempfile(fileext = fileext)
  magick::image_write(magick::image_blank(width, height, color), file_path, format = format)
  file_path
}

embedded_image_size <- function(svg_content) {
  data_uri <- regmatches(svg_content,
                         regexpr("data:image/jpeg;base64,[A-Za-z0-9+/=]+", svg_content))
  image_bytes <- base64enc::base64decode(sub("^data:image/jpeg;base64,", "", data_uri))
  info <- magick::image_info(magick::image_read(image_bytes))
  c(width = info$width, height = info$height)
}

# ============================================================================
# read_image_header()
# ============================================================================

test_that("read_image_header reads the size of each accepted format", {
  skip_if_not_installed("magick")

  for (image_format in c("png", "jpeg", "gif", "bmp")) {
    header <- read_image_header(write_test_image(image_format, 30, 20))
    expect_identical(header$format, image_format)
    expect_equal(c(header$width, header$height), c(30, 20))
  }
})

test_that("read_image_header reads a PNG size without the image data", {
  header <- read_image_header(write_test_bytes(png_header_bytes(20000, 20000), ".png"))
  expect_identical(header, list(format = "png", width = 20000, height = 20000))
})

test_that("read_image_header walks JPEG segments up to the first scan", {
  large_app_segment <- c(as.raw(c(0xFF, 0xE1, 0xFF, 0xFF)), raw(65533))
  small_app_segment <- c(as.raw(c(0xFF, 0xE2)), big_endian_16(16), raw(14))
  fill_byte <- as.raw(0xFF)
  progressive <- jpeg_header_bytes(0xC2, 4000, 3000)
  jpeg_bytes <- c(progressive[1:2], large_app_segment, small_app_segment,
                  fill_byte, progressive[-(1:2)], as.raw(c(0xFF, 0xD9)))

  header <- read_image_header(write_test_bytes(jpeg_bytes, ".jpg"))
  expect_identical(header, list(format = "jpeg", width = 4000, height = 3000,
                                scaled_decode = FALSE))
})

test_that("only a baseline 8-bit JPEG whose first scan holds every component is decoded scaled", {
  scaled_decode_of <- function(...) parse_image_header(jpeg_header_bytes(...))$scaled_decode

  expect_true(scaled_decode_of(0xC0, 64, 64))
  expect_true(scaled_decode_of(0xC0, 64, 64, components = 1))
  # One scan per component, a progressive frame, an extended frame, 12 bits
  expect_false(scaled_decode_of(0xC0, 64, 64, scan_components = 1))
  expect_false(scaled_decode_of(0xC2, 64, 64))
  expect_false(scaled_decode_of(0xC1, 64, 64))
  expect_false(scaled_decode_of(0xC0, 64, 64, precision = 12))
  # A second frame header, a frame length that does not match its
  # components (here three bytes too long, so the walk stays in step), and a
  # scan without a frame make the header unreadable
  baseline <- jpeg_header_bytes(0xC0, 64, 64)
  frame <- baseline[3:(2 + 2 + 8 + 9)]
  expect_null(parse_image_header(c(baseline[1:2], frame, baseline[-(1:2)])))
  long_frame <- c(frame[1:2], big_endian_16(20), frame[-(1:4)], raw(3))
  expect_null(parse_image_header(c(baseline[1:2], long_frame, baseline[-(1:(2 + length(frame)))])))
  expect_null(parse_image_header(c(baseline[1:2], baseline[-(1:(2 + length(frame)))])))
})

test_that("the header walk skips long runs of JPEG fill bytes", {
  baseline <- jpeg_header_bytes(0xC0, 64, 48)
  fill_run <- rep(as.raw(0xFF), 100000)

  expect_identical(parse_image_header(c(baseline[1:2], fill_run, baseline[-(1:3)]))[c("width", "height")],
                   list(width = 64, height = 48))
  expect_null(parse_image_header(c(baseline[1:2], fill_run)))
})

test_that("the header walk stops after 10,000 JPEG segments or 100,000 GIF sub-blocks", {
  baseline <- jpeg_header_bytes(0xC0, 64, 48)
  empty_comment <- as.raw(c(0xFF, 0xFE, 0x00, 0x02))
  jpeg_with_comments <- function(n_comments) {
    c(baseline[1:2], rep(empty_comment, n_comments), baseline[-(1:2)])
  }
  # The comments, the frame header and the scan header count as segments
  expect_false(is.null(parse_image_header(jpeg_with_comments(9998))))
  expect_null(parse_image_header(jpeg_with_comments(9999)))

  screen <- c(charToRaw("GIF89a"), little_endian_16(10), little_endian_16(10), as.raw(c(0, 0, 0)))
  frame <- c(as.raw(0x2C), little_endian_16(0), little_endian_16(0),
             little_endian_16(10), little_endian_16(10), as.raw(0))
  gif_with_sub_blocks <- function(n_sub_blocks) {
    c(screen, as.raw(c(0x21, 0xFE)), rep(as.raw(c(1, 0x41)), n_sub_blocks), as.raw(0), frame)
  }
  # The terminating empty sub-block counts too
  expect_false(is.null(parse_image_header(gif_with_sub_blocks(99999))))
  expect_null(parse_image_header(gif_with_sub_blocks(100000)))
})

test_that("a JPEG that cannot be decoded scaled is refused beyond 16 times the limit", {
  skip_if_not_installed("magick")
  # 4,096 pixels: within 256 times a limit of 20, beyond 16 times
  baseline_path <- write_test_image("jpeg", 64, 64)
  reduced <- read_snic_image(baseline_path, max_image_pixels = 20)
  reduced_info <- magick::image_info(reduced)
  expect_lte(reduced_info$width * reduced_info$height, 20)

  for (header_bytes in list(jpeg_header_bytes(0xC2, 64, 64),
                            jpeg_header_bytes(0xC0, 64, 64, scan_components = 1))) {
    jpeg_path <- write_test_bytes(c(header_bytes, as.raw(c(0xFF, 0xD9))), ".jpg")
    refusal <- expect_error(read_snic_image(jpeg_path, max_image_pixels = 20),
                            "The image has 64 x 64 pixels, more than the 320 that can be read with a limit of 20")
    expect_match(conditionMessage(refusal), "JPEG image that is not baseline with a single scan may have up to 16 times the limit.",
                 fixed = TRUE)
  }
})

test_that("read_image_header covers the first GIF frame beyond the logical screen", {
  gif_bytes <- c(
    charToRaw("GIF89a"), little_endian_16(10), little_endian_16(10),
    as.raw(c(0x80, 0, 0)), raw(6),                      # global colour table of 2
    as.raw(c(0x21, 0xF9, 4, 0, 0, 0, 0, 0)),            # graphic control extension
    as.raw(0x21), as.raw(0xFE), as.raw(3), charToRaw("abc"), as.raw(0),  # comment
    as.raw(0x2C), little_endian_16(5), little_endian_16(0),
    little_endian_16(100), little_endian_16(3), as.raw(0)
  )
  header <- read_image_header(write_test_bytes(gif_bytes, ".gif"))
  expect_identical(header, list(format = "gif", width = 105, height = 10,
                               screen = c(width = 10, height = 10),
                               frame = c(left = 5, top = 0, width = 100, height = 3)))
})

test_that("a GIF extension ImageMagick could read differently makes the header unreadable", {
  skip_if_not_installed("magick")
  screen <- c(charToRaw("GIF89a"), little_endian_16(10), little_endian_16(10), as.raw(c(0, 0, 0)))
  frame <- c(as.raw(0x2C), little_endian_16(0), little_endian_16(0),
             little_endian_16(10), little_endian_16(10), as.raw(0),
             as.raw(c(2, 2, 0x4C, 0x01, 0, 0x3B)))
  gif_with <- function(extension) c(screen, extension, frame)

  expect_identical(parse_image_header(gif_with(as.raw(c(0x21, 0xF9, 4, 0, 0, 0, 0, 0)))),
                   list(format = "gif", width = 10, height = 10,
                        screen = c(width = 10, height = 10),
                        frame = c(left = 0, top = 0, width = 10, height = 10)))
  # An application extension whose first sub-block is empty: ImageMagick
  # reads on past its end, so the frame header after it may not be the one
  # ImageMagick decodes
  empty_application <- gif_with(as.raw(c(0x21, 0xFF, 0)))
  expect_null(parse_image_header(empty_application))
  expect_error(read_snic_image(write_test_bytes(empty_application, ".gif"), max_image_pixels = 1e6),
               "must be a PNG, JPEG, GIF or BMP file")
  # First sub-blocks of the wrong size, an empty comment, an unknown label
  expect_null(parse_image_header(gif_with(as.raw(c(0x21, 0xF9, 5, 0, 0, 0, 0, 0, 0)))))
  expect_null(parse_image_header(gif_with(as.raw(c(0x21, 0x01, 11, raw(11), 0)))))
  expect_null(parse_image_header(gif_with(as.raw(c(0x21, 0xFF, 10, raw(10), 0)))))
  expect_null(parse_image_header(gif_with(as.raw(c(0x21, 0xFE, 0)))))
  expect_null(parse_image_header(gif_with(as.raw(c(0x21, 0x02, 1, 0, 0)))))
  # A screen and a first frame without pixels
  zero_size <- c(charToRaw("GIF89a"), little_endian_16(0), little_endian_16(0), as.raw(c(0, 0, 0)),
                 as.raw(0x2C), little_endian_16(0), little_endian_16(0),
                 little_endian_16(0), little_endian_16(0), as.raw(0))
  expect_null(parse_image_header(zero_size))
})

test_that("read_image_header reads both BMP header layouts", {
  file_header <- c(charToRaw("BM"), raw(12))
  core_header <- c(little_endian_32(12), little_endian_16(640), little_endian_16(480),
                   little_endian_16(1), little_endian_16(24))
  info_header <- c(little_endian_32(40), little_endian_32(640), little_endian_32(-480),
                   raw(28))

  expect_identical(read_image_header(write_test_bytes(c(file_header, core_header), ".bmp")),
                   list(format = "bmp", width = 640, height = 480))
  expect_identical(read_image_header(write_test_bytes(c(file_header, info_header), ".bmp")),
                   list(format = "bmp", width = 640, height = 480))
})

test_that("a BMP with an embedded JPEG or PNG, or an unknown header, makes the header unreadable", {
  skip_if_not_installed("magick")
  # A 10 x 10 header in front of an embedded 300 x 200 image: ImageMagick
  # decodes the embedded image at its own size
  bmp_with <- function(compression, dib_size = 40, pixel_data = raw(0)) {
    info_header <- c(little_endian_32(dib_size), little_endian_32(10), little_endian_32(10),
                     little_endian_16(1), little_endian_16(24), little_endian_32(compression),
                     little_endian_32(length(pixel_data)), raw(dib_size - 24))
    pixel_offset <- 14 + dib_size
    c(charToRaw("BM"), little_endian_32(pixel_offset + length(pixel_data)), raw(4),
      little_endian_32(pixel_offset), info_header, pixel_data)
  }
  for (embedded_format in c("jpeg", "png")) {
    compression <- if (embedded_format == "jpeg") 4 else 5
    embedded <- magick::image_write(magick::image_blank(300, 200, "red"), format = embedded_format)
    bmp_bytes <- bmp_with(compression, pixel_data = embedded)
    expect_null(parse_image_header(bmp_bytes))
    expect_error(read_snic_image(write_test_bytes(bmp_bytes, ".bmp"), max_image_pixels = 1000),
                 "must be a PNG, JPEG, GIF or BMP file")
  }
  expect_identical(parse_image_header(bmp_with(3)), list(format = "bmp", width = 10, height = 10))
  expect_null(parse_image_header(bmp_with(6)))
  expect_null(parse_image_header(bmp_with(0, dib_size = 64)))
})

test_that("read_image_header returns NULL for files it cannot read", {
  png_signature_only <- as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A))
  jpeg_scan_before_frame <- as.raw(c(0xFF, 0xD8, 0xFF, 0xDA, 0x00, 0x08, 0, 0, 0, 0, 0, 0))

  expect_null(read_image_header(write_test_bytes(charToRaw("not an image\n"), ".png")))
  expect_null(read_image_header(write_test_bytes(raw(0), ".png")))
  expect_null(read_image_header(write_test_bytes(png_signature_only, ".png")))
  expect_null(read_image_header(write_test_bytes(jpeg_scan_before_frame, ".jpg")))
  expect_null(read_image_header(write_test_bytes(png_header_bytes(0, 10), ".png")))
  png_without_ihdr <- png_header_bytes(10, 10)
  png_without_ihdr[13:16] <- charToRaw("tEXt")
  expect_null(read_image_header(write_test_bytes(png_without_ihdr, ".png")))
})

test_that("a JPEG marker libjpeg does not read as a segment makes the header unreadable", {
  skip_if_not_installed("magick")
  jpeg_path <- write_test_image("jpeg", 400, 600)
  jpeg_bytes <- readBin(jpeg_path, "raw", file.size(jpeg_path))
  # libjpeg drops FF 00 as a stuffed zero and skips to the next FF, so the
  # comment that follows hides this 10 x 10 frame header from libjpeg
  fake_frame <- c(as.raw(c(0xFF, 0xC0, 0x00, 0x11, 0x08)), big_endian_16(10), big_endian_16(10),
                  as.raw(c(0x03, 1, 0x11, 0, 2, 0x11, 0, 3, 0x11, 0)))
  hidden_frame <- c(as.raw(c(0xFF, 0x00, 0x00, 0x06, 0xFF, 0xFE)),
                    big_endian_16(2 + length(fake_frame)), fake_frame)
  crafted_path <- write_test_bytes(c(jpeg_bytes[1:2], hidden_frame, jpeg_bytes[-(1:2)]), ".jpg")

  expect_null(read_image_header(crafted_path))
  expect_error(read_snic_image(crafted_path, max_image_pixels = 1000),
               "must be a PNG, JPEG, GIF or BMP file")
  # Other markers that are not segments to libjpeg: a second SOI, DNL, TEM
  for (marker in c(0xD8, 0xDC, 0x01)) {
    inserted <- as.raw(c(0xFF, marker, 0x00, 0x04, 0x00, 0x00))
    expect_null(parse_image_header(c(jpeg_bytes[1:2], inserted, jpeg_bytes[-(1:2)])))
  }
})

# ============================================================================
# fit_pixel_budget() and check_max_image_pixels()
# ============================================================================

test_that("fit_pixel_budget stays within the budget and keeps the aspect ratio", {
  fitted <- fit_pixel_budget(4000, 3000, 1e6)
  expect_lte(fitted$width * fitted$height, 1e6)
  expect_equal(fitted$width / fitted$height, 4 / 3, tolerance = 0.01)

  extreme <- fit_pixel_budget(100000, 1, 1000)
  expect_lte(extreme$width * extreme$height, 1000)
  expect_gte(extreme$height, 1)

  expect_identical(fit_pixel_budget(400, 600, 240000), list(width = 400, height = 600))
})

test_that("check_max_image_pixels accepts NULL or one number of at least 1", {
  expect_silent(check_max_image_pixels(NULL))
  expect_silent(check_max_image_pixels(1))
  expect_silent(check_max_image_pixels(1e6))
  for (invalid_value in list(0, -5, NA_real_, Inf, "1e6", c(1, 2))) {
    expect_error(check_max_image_pixels(invalid_value), "max_image_pixels")
  }
})

# ============================================================================
# read_snic_image() and load_image_for_snic()
# ============================================================================

test_that("without a limit, the image is read as magick reads it", {
  skip_if_not_installed("magick")
  jpeg_path <- write_test_image("jpeg", 30, 20, "tomato")

  direct_pixels <- magick::image_data(magick::image_read(jpeg_path), channels = "rgb")
  reader_pixels <- magick::image_data(read_snic_image(jpeg_path), channels = "rgb")
  expect_identical(reader_pixels, direct_pixels)

  loaded <- load_image_for_snic(jpeg_path)
  expect_equal(c(loaded$width, loaded$height), c(30, 20))
})

test_that("a limit reduces a larger image and keeps a smaller one", {
  skip_if_not_installed("magick")
  png_path <- write_test_image("png", 300, 200)

  # 60,000 pixels: within 16 times the limit, so decoded and then reduced
  reduced <- load_image_for_snic(png_path, max_image_pixels = 20000)
  expect_lte(reduced$width * reduced$height, 20000)
  expect_equal(reduced$width / reduced$height, 1.5, tolerance = 0.05)
  expect_identical(dim(reduced$array), c(as.integer(reduced$height), as.integer(reduced$width), 3L))

  kept <- load_image_for_snic(png_path, max_image_pixels = 60000)
  expect_equal(c(kept$width, kept$height), c(300, 200))
})

test_that("a JPEG over the limit is decoded at a reduced scale", {
  skip_if_not_installed("magick")
  jpeg_path <- write_test_image("jpeg", 400, 600)
  png_path <- write_test_image("png", 400, 600)

  real_image_read <- magick::image_read
  read_defines <- list()
  decoded_pixels <- numeric()
  local_mocked_bindings(
    image_read = function(path, ..., defines = NULL) {
      read_defines[[length(read_defines) + 1]] <<- list(defines)
      decoded <- real_image_read(path, ..., defines = defines)
      decoded_info <- magick::image_info(decoded)
      decoded_pixels[[length(decoded_pixels) + 1]] <<- decoded_info$width * decoded_info$height
      decoded
    },
    .package = "magick"
  )

  read_snic_image(jpeg_path, max_image_pixels = 1000)
  read_snic_image(png_path, max_image_pixels = 60000)
  read_snic_image(jpeg_path, max_image_pixels = 240000)

  expect_length(read_defines, 3)
  expect_named(read_defines[[1]][[1]], c("profile:skip", "jpeg:size"))
  expect_null(read_defines[[2]][[1]])
  expect_identical(read_defines[[3]][[1]], c("profile:skip" = "IPTC"))
  # libjpeg decodes the 400 x 600 JPEG at 1/8 scale, within four times the limit
  expect_equal(decoded_pixels, c(50 * 75, 400 * 600, 400 * 600))
})

test_that("a limit reads a JPEG's APP13 segment by its length, as the header walk does", {
  skip_if_not_installed("magick")
  real_jpeg_path <- write_test_image("jpeg", 64, 48)
  real_jpeg <- readBin(real_jpeg_path, "raw", n = file.size(real_jpeg_path))
  # What the header walk reads after the APP13 segment: a 10 x 10 frame and its scan
  hidden_frame <- jpeg_header_bytes(0xC0, 10, 10, components = 1)[-(1:2)]
  # ImageMagick's IPTC reader stops after 10 bytes of these segments; a
  # comment starting there would hide the frame above from libjpeg
  for (segment_lead in list(charToRaw("ABCDEFGHIJ"), charToRaw("Photoshop "))) {
    tail_padding <- if (identical(segment_lead, charToRaw("Photoshop "))) raw(7) else raw(1)
    comment_length <- length(tail_padding) + length(hidden_frame) + 2
    app13_data <- c(segment_lead, as.raw(c(0xFF, 0xFE)), big_endian_16(comment_length), tail_padding)
    crafted <- c(real_jpeg[1:2], as.raw(c(0xFF, 0xED)), big_endian_16(length(app13_data) + 2),
                 app13_data, hidden_frame, real_jpeg[-(1:2)])
    crafted_path <- write_test_bytes(crafted, ".jpg")
    expect_equal(read_image_header(crafted_path)[c("width", "height")], list(width = 10, height = 10))
    # libjpeg reads the hidden frame too, which has no quantization table
    expect_error(read_snic_image(crafted_path, max_image_pixels = 100))
  }

  # An IPTC record in a Photoshop resource still decodes
  iptc_record <- as.raw(c(0x1C, 0x02, 0x00, 0x00, 0x02, 0x00, 0x04))
  resource <- c(charToRaw("8BIM"), as.raw(c(0x04, 0x04, 0, 0)), big_endian_32(length(iptc_record)),
                iptc_record, as.raw(0))
  app13_data <- c(charToRaw("Photoshop 3.0"), as.raw(0), resource)
  with_iptc <- c(real_jpeg[1:2], as.raw(c(0xFF, 0xED)), big_endian_16(length(app13_data) + 2),
                 app13_data, real_jpeg[-(1:2)])
  decoded <- read_snic_image(write_test_bytes(with_iptc, ".jpg"), max_image_pixels = 1e4)
  expect_equal(unlist(magick::image_info(decoded)[c("width", "height")]), c(width = 64, height = 48))
})

test_that("a limit keeps the metadata ImageMagick reads from an ordinary PNG", {
  skip_if_not_installed("magick")
  expect_identical(crc32_of(charToRaw("IEND")), 2923585666)
  # ImageMagick writes a photo's EXIF properties as text chunks, its XMP as
  # a compressed raw profile and its colour profile as an iCCP chunk
  photo_path <- system.file("extdata", "sample_image.jpg", package = "jigsawR")
  png_path <- tempfile(fileext = ".png")
  magick::image_write(magick::image_read(photo_path), png_path, format = "png")
  png_bytes <- readBin(png_path, "raw", n = file.size(png_path))
  chunk_names <- png_chunk_names(png_bytes)
  expect_true(all(c("iCCP", "zTXt") %in% chunk_names))
  expect_gt(sum(chunk_names == "tEXt"), 32)
  expect_identical(png_without_unreadable_metadata(png_bytes), png_bytes)

  # The 400 x 600 image under the limit, and over it, where it is reduced
  for (pixel_limit in c(1e6, 20000)) {
    loaded <- load_image_for_snic(png_path, max_image_pixels = pixel_limit)
    expect_lte(loaded$width * loaded$height, pixel_limit)
    expect_match(encode_image_base64(png_path, pixel_limit), "^data:image/jpeg;base64,")
  }
  expect_identical(encode_image_base64(png_path, 1e6), encode_image_base64(png_path, NULL))
})

test_that("a limit leaves out PNG metadata that declares more than it holds", {
  skip_if_not_installed("magick")
  # The 16 hexadecimal digits of an 8-byte raw profile
  raw_profile <- function(declared) charToRaw(sprintf("\nexif\n%8.0f\n4578696600004d4d\n", declared))
  raw_profile_chunk <- function(chunk_type, declared) {
    keyword <- charToRaw("Raw profile type exif")
    switch(chunk_type,
      tEXt = png_chunk("tEXt", c(keyword, as.raw(0), raw_profile(declared))),
      zTXt = png_chunk("zTXt", c(keyword, as.raw(c(0, 0)), memCompress(raw_profile(declared), "gzip"))),
      iTXt = png_chunk("iTXt", c(keyword, as.raw(c(0, 0, 0, 0, 0)), raw_profile(declared))),
      iTXt_compressed = png_chunk("iTXt", c(keyword, as.raw(c(0, 1, 0, 0, 0)),
                                            memCompress(raw_profile(declared), "gzip"))))
  }
  icc_chunk <- function(declared, held) {
    png_chunk("iCCP", c(charToRaw("icc"), as.raw(c(0, 0)),
                        memCompress(c(big_endian_32(declared), raw(held - 4)), "gzip")))
  }
  keeps <- function(chunk) {
    png_bytes <- png_with_chunks(list(chunk))
    identical(png_without_unreadable_metadata(png_bytes), png_bytes)
  }
  for (chunk_type in c("tEXt", "zTXt", "iTXt", "iTXt_compressed")) {
    expect_true(keeps(raw_profile_chunk(chunk_type, 8)))
    expect_false(keeps(raw_profile_chunk(chunk_type, 9)))
    expect_false(keeps(raw_profile_chunk(chunk_type, 1e5)))
  }
  expect_true(keeps(icc_chunk(200, 200)))
  expect_false(keeps(icc_chunk(201, 200)))
  expect_false(keeps(icc_chunk(1e5, 200)))
  expect_false(keeps(icc_chunk(100, 200)))
  expect_false(keeps(png_chunk("iCCP", c(charToRaw("icc"), as.raw(c(0, 0)), as.raw(1:50)))))
  # A profile too short to hold its length, a compression method other than
  # 0 and a chunk without a keyword are left out too
  expect_false(keeps(png_chunk("iCCP", c(charToRaw("icc"), as.raw(c(0, 0)), memCompress(as.raw(1:2), "gzip")))))
  expect_false(keeps(png_chunk("zTXt", c(charToRaw("key"), as.raw(c(0, 1)), memCompress(charToRaw("value"), "gzip")))))
  expect_false(keeps(png_chunk("iCCP", c(charToRaw("icc"), as.raw(c(0, 1)),
                                         memCompress(c(big_endian_32(200), raw(196)), "gzip")))))
  expect_false(keeps(png_chunk("tEXt", c(as.raw(0), charToRaw("value")))))
  # Text that is not a raw profile is kept as it is
  expect_true(keeps(png_chunk("tEXt", c(charToRaw("Comment"), as.raw(0), charToRaw("\nexif\n 999\n")))))

  # The image loads without the chunks left out
  png_path <- write_test_bytes(png_with_chunks(list(
    raw_profile_chunk("tEXt", 1e5), raw_profile_chunk("zTXt", 1e5), icc_chunk(1e5, 200))), ".png")
  expect_identical(png_chunk_names(png_without_unreadable_metadata(readBin(png_path, "raw", n = 1000))),
                   c("IHDR", "IDAT", "IEND"))
  expect_equal(load_image_for_snic(png_path, max_image_pixels = 100)$width, 1)

  # libpng reads nothing after IEND, so those bytes are copied unchanged
  after_end <- c(png_with_chunks(list()), raw_profile_chunk("tEXt", 1e5))
  expect_identical(png_without_unreadable_metadata(after_end), after_end)
})

test_that("a limit ends the copy of a PNG cut short after its last complete chunk", {
  complete <- png_with_chunks(list())
  # The signature and IHDR take 33 bytes, IEND the last 12
  before_text <- complete[1:33]
  without_end <- complete[seq_len(length(complete) - 12)]
  # A chunk that declares more bytes than the file holds, and a chunk header
  # without its data
  declares_more <- c(before_text, big_endian_32(100), charToRaw("tEXt"), as.raw(1:3))
  expect_identical(png_without_unreadable_metadata(declares_more), before_text)
  header_only <- c(before_text, big_endian_32(100), charToRaw("tEXt"))
  expect_identical(png_without_unreadable_metadata(header_only), before_text)
  # The same with more than a chunk header left, for a checked and an unchecked chunk type
  for (chunk_type in c("tEXt", "prIv")) {
    longer_cut <- c(before_text, big_endian_32(100), charToRaw(chunk_type), as.raw(1:20))
    expect_identical(png_without_unreadable_metadata(longer_cut), before_text)
  }
  # An IEND cut short
  expect_identical(png_without_unreadable_metadata(complete[seq_len(length(complete) - 3)]), without_end)
  # A file that ends after a complete chunk is copied as it is
  expect_identical(png_without_unreadable_metadata(without_end), without_end)
  # A chunk left out (a text without a keyword) before the end of the copy
  with_left_out <- c(before_text, png_chunk("tEXt", c(as.raw(0), charToRaw("value"))),
                     big_endian_32(100), charToRaw("tEXt"))
  expect_identical(png_without_unreadable_metadata(with_left_out), before_text)

  # A whole image without IEND, then a chunk cut short: ImageMagick fails on
  # the copy as it does on the file, though it reads the image with IEND
  skip_if_not_installed("magick")
  with_text <- png_with_chunks(list(png_chunk("tEXt", c(charToRaw("Comment"), as.raw(0), charToRaw("a test")))))
  whole_without_end <- with_text[seq_len(length(with_text) - 12)]
  image_then_cut <- c(whole_without_end, big_endian_32(100), charToRaw("tEXt"), as.raw(1:20))
  expect_identical(png_without_unreadable_metadata(image_then_cut), whole_without_end)
  loaded <- load_image_for_snic(write_test_bytes(with_text, ".png"), max_image_pixels = 100)
  expect_equal(c(loaded$width, loaded$height), c(1, 1))
  png_path <- write_test_bytes(image_then_cut, ".png")
  expect_error(load_image_for_snic(png_path, max_image_pixels = 100))
  expect_error(load_image_for_snic(png_path))
})

test_that("a limit checks at most 1,000 PNG text chunks and reads at most 100,000 chunks", {
  text_chunk <- png_chunk("tEXt", c(charToRaw("key"), as.raw(0), charToRaw("value")))
  png_bytes <- png_with_chunks(rep(list(text_chunk), 5))
  # Text chunks after the first max_checked_chunks are left out unchecked
  filtered <- png_without_unreadable_metadata(png_bytes, max_checked_chunks = 3)
  expect_equal(sum(png_chunk_names(filtered) == "tEXt"), 3)
  # IHDR, 5 tEXt, IDAT and IEND: 8 chunks
  expect_identical(png_without_unreadable_metadata(png_bytes, max_chunks = 8), png_bytes)
  expect_null(png_without_unreadable_metadata(png_bytes, max_chunks = 7))
  # By default, text chunks after the first 1,000 are left out
  filtered <- png_without_unreadable_metadata(png_with_chunks(rep(list(text_chunk), 1001)))
  expect_equal(sum(png_chunk_names(filtered) == "tEXt"), 1000)

  skip_if_not_installed("magick")
  many_chunks <- png_with_chunks(rep(list(png_chunk("prIv", raw(0))), 100000))
  refusal <- expect_error(read_snic_image(write_test_bytes(many_chunks, ".png"), max_image_pixels = 100),
                          "The image has more than 100,000 PNG chunks")
  expect_null(conditionCall(refusal))
  expect_false(grepl("\n", refusal$message))
  expect_lte(nchar(refusal$message), 120)
})

test_that("a limit leaves out a colour profile beyond the budget, and the image still loads", {
  skip_if_not_installed("magick")
  photo_path <- system.file("extdata", "sample_image.jpg", package = "jigsawR")
  png_path <- tempfile(fileext = ".png")
  magick::image_write(magick::image_read(photo_path), png_path, format = "png")
  # ImageMagick 7 writes the colour profile a second time, as zTXt text
  png_bytes <- png_without_chunks(readBin(png_path, "raw", n = file.size(png_path)), "zTXt")
  # The iCCP chunk ImageMagick wrote, with 70,000 bytes that do not compress
  # added to its profile, whose header gives the profile's size
  iccp_at <- grepRaw(charToRaw("iCCP"), png_bytes, fixed = TRUE) - 4
  data_length <- sum(as.numeric(png_bytes[iccp_at:(iccp_at + 3)]) * c(16777216, 65536, 256, 1))
  chunk_data <- png_bytes[(iccp_at + 8):(iccp_at + 7 + data_length)]
  keyword_end <- match(as.raw(0), chunk_data)
  profile <- memDecompress(chunk_data[(keyword_end + 2):length(chunk_data)], "gzip")
  set.seed(145)
  profile <- c(profile, as.raw(sample(0:255, 70000, replace = TRUE)))
  profile[1:4] <- big_endian_32(length(profile))
  large_iccp <- png_chunk("iCCP", c(chunk_data[seq_len(keyword_end + 1)], memCompress(profile, "gzip")))
  expect_gt(length(large_iccp) - 12, 65536)
  large_path <- write_test_bytes(c(png_bytes[seq_len(iccp_at - 1)], large_iccp,
                                   png_bytes[(iccp_at + 12 + data_length):length(png_bytes)]), ".png")

  embeds_profile <- function(pixel_limit) {
    data_uri <- encode_image_base64(large_path, pixel_limit)
    jpeg_bytes <- base64enc::base64decode(sub("^data:image/jpeg;base64,", "", data_uri))
    length(grepRaw(charToRaw("ICC_PROFILE"), jpeg_bytes, fixed = TRUE)) > 0
  }
  expect_true(embeds_profile(NULL))
  expect_false(embeds_profile(1e6))
  expect_equal(load_image_for_snic(large_path, max_image_pixels = 1e6)$width, 400)
  expect_identical(magick::image_data(read_snic_image(large_path, max_image_pixels = 1e6)),
                   magick::image_data(read_snic_image(large_path, max_image_pixels = NULL)))
})

test_that("the embedded JPEG loses its metadata only when that is over the size to keep", {
  skip_if_not_installed("magick")
  photo_path <- system.file("extdata", "sample_image.jpg", package = "jigsawR")
  img <- read_snic_image(photo_path)
  with_metadata <- magick::image_write(img, format = "jpeg", quality = 90)
  stripped <- magick::image_write(magick::image_strip(img), format = "jpeg", quality = 90)
  metadata_size <- length(with_metadata) - length(stripped)
  expect_gt(metadata_size, 1000)

  expect_identical(write_jpeg_bytes(img), with_metadata)
  expect_identical(write_jpeg_bytes(img, metadata_size), with_metadata)
  expect_identical(write_jpeg_bytes(img, metadata_size - 1), stripped)
  # The image passed in keeps its metadata, and the pixels are the same
  expect_identical(magick::image_write(img, format = "jpeg", quality = 90), with_metadata)
  expect_identical(magick::image_data(magick::image_read(stripped)),
                   magick::image_data(magick::image_read(with_metadata)))

  # encode_image_base64() embeds what write_jpeg_bytes() returns by default
  expect_identical(formals(write_jpeg_bytes)$max_metadata_bytes, 1048576)
  local_mocked_bindings(write_jpeg_bytes = function(img) charToRaw("bytes to embed"))
  expect_identical(encode_image_base64(photo_path),
                   paste0("data:image/jpeg;base64,", base64enc::base64encode(charToRaw("bytes to embed"))))
})

test_that("a limit keeps compressed PNG metadata up to 64 KiB in total", {
  set.seed(145)
  # Random letters barely compress, so each chunk keeps about 6,000 bytes
  chunks <- lapply(seq_len(20), function(chunk_index) {
    png_chunk("zTXt", c(charToRaw(sprintf("key%02d", chunk_index)), as.raw(c(0, 0)),
                        memCompress(as.raw(sample(65:90, 10000, replace = TRUE)), "gzip")))
  })
  budget_left <- 65536
  expected_kept <- 0
  for (chunk in chunks) {
    if (length(chunk) - 12 <= budget_left) {
      budget_left <- budget_left - (length(chunk) - 12)
      expected_kept <- expected_kept + 1
    }
  }
  expect_gt(expected_kept, 5)
  expect_lt(expected_kept, 20)
  filtered <- png_without_unreadable_metadata(png_with_chunks(chunks))
  expect_equal(sum(png_chunk_names(filtered) == "zTXt"), expected_kept)

  # A chunk that uses exactly the budget left is kept
  one_chunk <- png_with_chunks(chunks[1])
  chunk_size <- length(chunks[[1]]) - 12
  expect_identical(png_without_unreadable_metadata(one_chunk, compressed_budget = chunk_size), one_chunk)
  expect_false(identical(png_without_unreadable_metadata(one_chunk, compressed_budget = chunk_size - 1),
                         one_chunk))
  # Compressed iTXt chunks count against the budget too
  itxt_chunks <- lapply(1:2, function(chunk_index) {
    png_chunk("iTXt", c(charToRaw(sprintf("key%02d", chunk_index)), as.raw(c(0, 1, 0, 0, 0)),
                        memCompress(as.raw(sample(65:90, 1000, replace = TRUE)), "gzip")))
  })
  itxt_size <- length(itxt_chunks[[1]]) - 12
  filtered <- png_without_unreadable_metadata(png_with_chunks(itxt_chunks),
                                              compressed_budget = round(1.5 * itxt_size))
  expect_equal(sum(png_chunk_names(filtered) == "iTXt"), 1)
})

test_that("a compressed PNG chunk left out uses up its size of the budget", {
  # A colour profile that declares more bytes than it holds, and a text
  failing_icc <- png_chunk("iCCP", c(charToRaw("icc"), as.raw(c(0, 0)),
                                     memCompress(c(big_endian_32(201), raw(196)), "gzip")))
  kept_text <- png_chunk("zTXt", c(charToRaw("key"), as.raw(c(0, 0)), memCompress(charToRaw("value"), "gzip")))
  icc_size <- length(failing_icc) - 12
  text_size <- length(kept_text) - 12
  icc_data <- failing_icc[9:(length(failing_icc) - 4)]
  checked <- check_png_metadata_chunk("iCCP", icc_data, 65536)
  expect_false(checked$keep)
  expect_equal(checked$used, icc_size)
  # A chunk larger than the budget left is not decompressed and uses up nothing
  expect_equal(check_png_metadata_chunk("iCCP", icc_data, icc_size - 1)$used, 0)
  # Other compressed chunks that fail their check use up their size too
  raw_profile_text <- charToRaw(sprintf("\nexif\n%8.0f\n4578696600004d4d\n", 9))
  failing_chunks <- list(
    iCCP_short = c(charToRaw("icc"), as.raw(c(0, 0)), memCompress(as.raw(1:2), "gzip")),
    iCCP_undecompressible = c(charToRaw("icc"), as.raw(c(0, 0)), as.raw(1:50)),
    zTXt_raw_profile = c(charToRaw("Raw profile type exif"), as.raw(c(0, 0)), memCompress(raw_profile_text, "gzip")),
    iTXt_raw_profile = c(charToRaw("Raw profile type exif"), as.raw(c(0, 1, 0, 0, 0)), memCompress(raw_profile_text, "gzip"))
  )
  for (chunk_kind in names(failing_chunks)) {
    chunk_data <- failing_chunks[[chunk_kind]]
    checked <- check_png_metadata_chunk(sub("_.*", "", chunk_kind), chunk_data, 65536)
    expect_false(checked$keep, label = chunk_kind)
    expect_equal(checked$used, length(chunk_data), label = chunk_kind)
  }
  # After the profile is left out, the budget left must still hold the text
  png_bytes <- png_with_chunks(list(failing_icc, kept_text))
  filtered <- png_without_unreadable_metadata(png_bytes, compressed_budget = icc_size + text_size - 1)
  expect_identical(png_chunk_names(filtered), c("IHDR", "IDAT", "IEND"))
  filtered <- png_without_unreadable_metadata(png_bytes, compressed_budget = icc_size + text_size)
  expect_identical(png_chunk_names(filtered), c("IHDR", "zTXt", "IDAT", "IEND"))
})

test_that("raw_profile_is_readable reads the declared length as ImageMagick does", {
  readable <- function(text) raw_profile_is_readable(charToRaw(text))
  expect_true(readable("\nexif\n       8\n4578696600004d4d\n"))
  expect_true(readable("\nexif\n8 4578 6966 0000 4d4d"))
  expect_false(readable("\nexif\n       9\n4578696600004d4d\n"))
  # Upper-case digits are not hexadecimal digits to the reader
  expect_false(readable("\nexif\n       8\n4578696600004D4D\n"))
  # No newline after the first byte, no length, a length the text ends in,
  # a length followed by another character, or a length of 0
  expect_false(readable("\nexif       8 4578696600004d4d"))
  expect_false(readable("\nexif\n   \n"))
  expect_false(readable("\nexif\n       8"))
  expect_false(readable("\nexif\n       8x4578696600004d4d"))
  expect_false(readable("\nexif\n       0\n"))
  # A length of up to 10 digits, as ImageMagick writes it
  expect_true(readable("\nexif\n0000000008\n4578696600004d4d\n"))
  expect_false(readable("\nexif\n00000000008\n4578696600004d4d\n"))
  expect_false(readable("\n"))
  # Digits counted over more than one slice of 1,048,576 bytes
  long_profile <- function(declared) sprintf("\nexif\n%.0f\n%s", declared, strrep("0a", 600000))
  expect_true(readable(long_profile(600000)))
  expect_false(readable(long_profile(600001)))
})

test_that("a limit decodes a temporary copy of the checked bytes, not the caller's path", {
  skip_if_not_installed("magick")
  png_path <- write_test_image("png", 30, 20)
  real_image_read <- magick::image_read
  read_specs <- character()
  copied_bytes <- list()
  local_mocked_bindings(
    image_read = function(path, ...) {
      read_specs[[length(read_specs) + 1]] <<- path
      copy_path <- sub("^png:(.*)\\[0\\]$", "\\1", path)
      copied_bytes[[length(copied_bytes) + 1]] <<- readBin(copy_path, "raw", file.size(copy_path))
      real_image_read(path, ...)
    },
    .package = "magick"
  )

  # The caller's path as given, and relative to the working directory
  read_snic_image(png_path, max_image_pixels = 1e6)
  previous_dir <- setwd(dirname(png_path))
  tryCatch(read_snic_image(basename(png_path), max_image_pixels = 1e6),
           finally = setwd(previous_dir))

  expect_length(read_specs, 2)
  for (k in seq_along(read_specs)) {
    expect_match(read_specs[[k]], "^png:.+\\.png\\[0\\]$")
    expect_false(grepl(basename(png_path), read_specs[[k]], fixed = TRUE))
    expect_identical(copied_bytes[[k]], readBin(png_path, "raw", file.size(png_path)))
    copy_path <- sub("^png:(.*)\\[0\\]$", "\\1", read_specs[[k]])
    expect_false(file.exists(copy_path))
  }
})

test_that("a JPEG may be 16 times larger than other formats before it is refused", {
  skip_if_not_installed("magick")
  jpeg_path <- write_test_image("jpeg", 400, 600)
  png_path <- write_test_image("png", 400, 600)

  # 240,000 pixels: within 256 times a limit of 1,000 for a JPEG, beyond 16 times for a PNG
  reduced <- read_snic_image(jpeg_path, max_image_pixels = 1000)
  reduced_info <- magick::image_info(reduced)
  expect_lte(reduced_info$width * reduced_info$height, 1000)

  refusal <- expect_error(read_snic_image(png_path, max_image_pixels = 1000),
                          "The image has 400 x 600 pixels, more than the 16,000 that can be read with a limit of 1,000")
  expect_match(conditionMessage(refusal), "A PNG image may have up to 16 times the limit.", fixed = TRUE)
})

test_that("an image may have 16 times the limit, a single-scan baseline JPEG 256 times", {
  skip_if_not_installed("magick")
  png_path <- write_test_image("png", 300, 200)
  jpeg_path <- write_test_image("jpeg", 400, 600)

  # 60,000 pixels: 16 times 3,750, but more than 16 times 3,749
  expect_s3_class(read_snic_image(png_path, max_image_pixels = 3750), "magick-image")
  expect_error(read_snic_image(png_path, max_image_pixels = 3749),
               "The image has 300 x 200 pixels, more than the 59,984 that")
  # 240,000 pixels: 256 times 937.5, but more than 256 times 937
  expect_s3_class(read_snic_image(jpeg_path, max_image_pixels = 937.5), "magick-image")
  refusal <- expect_error(read_snic_image(jpeg_path, max_image_pixels = 937),
                          "The image has 400 x 600 pixels, more than the 239,872 that")
  expect_match(conditionMessage(refusal), "baseline JPEG image with a single scan may have up to 256 times")
})

test_that("a size-limited image is read only through a temporary path magick reads as given", {
  skip_if_not_installed("magick")
  expect_true(temp_path_is_readable_by_magick("C:/Users/me/AppData/Local/Temp/RtmpX/file.png", "windows"))
  expect_false(temp_path_is_readable_by_magick("//wsl.localhost/Ubuntu/tmp/RtmpX/file.png", "windows"))
  expect_false(temp_path_is_readable_by_magick("\\\\server\\share\\file.png", "windows"))
  expect_true(temp_path_is_readable_by_magick("/tmp/RtmpX/file.png", "unix"))

  png_path <- write_test_image("png", 30, 20)
  local_mocked_bindings(temp_path_is_readable_by_magick = function(...) FALSE)
  expect_error(read_snic_image(png_path, max_image_pixels = 1e6),
               "Cannot read a size-limited image through the temporary folder")
})

test_that("a limit refuses an oversized image before decoding it", {
  # The file holds no image data: decoding it would fail with a different error
  bomb_path <- write_test_bytes(png_header_bytes(20000, 20000), ".png")
  expect_error(read_snic_image(bomb_path, max_image_pixels = 1e6),
               "The image has 20000 x 20000 pixels, more than the 16,000,000 that can be read with a limit of 1,000,000")
})

test_that("an image refusal names no function and fits on one short line", {
  bomb_path <- write_test_bytes(png_header_bytes(20000, 20000), ".png")
  text_path <- write_test_bytes(charToRaw("not an image\n"), ".png")

  # The Shiny app shows only the first line, cut at 120 characters
  headlines <- c("20000 x 20000 pixels, more than the 16,000,000 that can be read with a limit of 1,000,000",
                 "must be a PNG, JPEG, GIF or BMP file")
  image_paths <- c(bomb_path, text_path)
  for (case_index in seq_along(image_paths)) {
    refusal <- expect_error(read_snic_image(image_paths[[case_index]], max_image_pixels = 1e6))
    expect_null(conditionCall(refusal))
    expect_match(refusal$message, headlines[[case_index]], fixed = TRUE)
    expect_false(grepl("\n", refusal$message, fixed = TRUE))
    expect_lte(nchar(refusal$message), 120)
  }
})

test_that("a limit refuses a file that is not a PNG, JPEG, GIF or BMP", {
  skip_if_not_installed("magick")
  text_path <- write_test_bytes(charToRaw("not an image\n"), ".png")

  expect_error(read_snic_image(text_path, max_image_pixels = 1e6),
               "must be a PNG, JPEG, GIF or BMP file")
  # Without a limit, the file goes to magick as before
  expect_error(read_snic_image(text_path), class = "Magick::ErrorCorruptImage")
})

test_that("a limit reads the format the header names, whatever the extension", {
  skip_if_not_installed("magick")
  png_named_jpg <- write_test_image("png", 30, 20, fileext = ".jpg")

  image <- read_snic_image(png_named_jpg, max_image_pixels = 1e6)
  expect_identical(magick::image_info(image)$format, "PNG")
})

test_that("only the first frame of a multi-frame image is read", {
  skip_if_not_installed("magick")
  gif_path <- tempfile(fileext = ".gif")
  magick::image_write(c(magick::image_blank(20, 10, "red"), magick::image_blank(20, 10, "blue")),
                      gif_path, format = "gif")

  # With a limit, only the first frame is decoded
  real_image_read <- magick::image_read
  decoded_frames <- integer()
  local_mocked_bindings(
    image_read = function(...) {
      decoded <- real_image_read(...)
      decoded_frames[[length(decoded_frames) + 1]] <<- length(decoded)
      decoded
    },
    .package = "magick"
  )
  read_snic_image(gif_path, max_image_pixels = 1e6)
  expect_identical(decoded_frames, 1L)

  for (pixel_limit in list(NULL, 1e6)) {
    first_frame <- read_snic_image(gif_path, max_image_pixels = pixel_limit)
    expect_length(first_frame, 1)
    first_pixel <- magick::image_data(first_frame, channels = "rgb")[, 1, 1]
    expect_identical(as.integer(first_pixel), c(255L, 0L, 0L))

    loaded <- load_image_for_snic(gif_path, max_image_pixels = pixel_limit)
    expect_equal(c(loaded$width, loaded$height), c(20, 10))
  }
})

test_that("a GIF frame smaller than its canvas is read on its canvas", {
  skip_if_not_installed("magick")
  offset_frame <- magick::image_page(magick::image_blank(10, 10, "red"), "40x30+5+5")
  full_frame <- magick::image_page(magick::image_blank(40, 30, "blue"), "40x30+0+0")
  single_path <- tempfile(fileext = ".gif")
  multi_path <- tempfile(fileext = ".gif")
  magick::image_write(offset_frame, single_path, format = "gif")
  magick::image_write(c(offset_frame, full_frame), multi_path, format = "gif")

  for (gif_path in c(single_path, multi_path)) {
    for (pixel_limit in list(NULL, 1e6)) {
      loaded <- load_image_for_snic(gif_path, max_image_pixels = pixel_limit)
      expect_equal(c(loaded$width, loaded$height), c(40, 30))
      expect_equal(dim(loaded$array), c(30, 40, 3))
      embedded <- embedded_image_size(paste0('<image href="', encode_image_base64(gif_path, pixel_limit), '"/>'))
      expect_equal(unname(embedded), c(40, 30))
    }
  }
})

test_that("a GIF frame beyond the logical screen enlarges the canvas to contain it", {
  skip_if_not_installed("magick")
  # Frames red on the left half and blue on the right, so placement shows
  two_colour <- function(width, height) {
    magick::image_append(c(magick::image_blank(width / 2, height, "red"),
                           magick::image_blank(width / 2, height, "blue")))
  }
  write_gif <- function(frames, screen = NULL) {
    gif_path <- tempfile(fileext = ".gif")
    magick::image_write(frames, gif_path, format = "gif")
    if (!is.null(screen)) {
      # magick writes a screen that contains the frame; shrink it afterwards
      gif_bytes <- readBin(gif_path, "raw", n = file.size(gif_path))
      gif_bytes[7:10] <- c(little_endian_16(screen[[1]]), little_endian_16(screen[[2]]))
      writeBin(gif_bytes, gif_path)
    }
    gif_path
  }
  pixel_at <- function(img, x, y) {
    as.integer(magick::image_data(img, channels = "rgb")[, x + 1, y + 1])
  }
  cases <- list(
    list(path = write_gif(two_colour(100, 30), screen = c(40, 30)),
         canvas = c(100, 30), frame = c(0, 0, 100, 30)),
    list(path = write_gif(c(two_colour(100, 30), magick::image_blank(100, 30, "green")), screen = c(40, 30)),
         canvas = c(100, 30), frame = c(0, 0, 100, 30)),
    list(path = write_gif(magick::image_page(two_colour(10, 10), "40x30+35+25")),
         canvas = c(45, 35), frame = c(35, 25, 10, 10))
  )
  for (gif_case in cases) {
    frame <- gif_case$frame
    for (pixel_limit in list(NULL, 1e6)) {
      img <- read_snic_image(gif_case$path, max_image_pixels = pixel_limit)
      info <- magick::image_info(img)
      expect_equal(c(info$width, info$height), gif_case$canvas)
      expect_identical(pixel_at(img, frame[1], frame[2]), c(255L, 0L, 0L))
      expect_identical(pixel_at(img, frame[1] + frame[3] - 1, frame[2] + frame[4] - 1), c(0L, 0L, 255L))
      embedded <- embedded_image_size(paste0('<image href="', encode_image_base64(gif_case$path, pixel_limit), '"/>'))
      expect_equal(unname(embedded), gif_case$canvas)
    }
  }

  # A frame that covers its screen exactly is used without drawing it again
  real_image_coalesce <- magick::image_coalesce
  coalesced <- 0L
  local_mocked_bindings(
    image_coalesce = function(...) {
      coalesced <<- coalesced + 1L
      real_image_coalesce(...)
    },
    .package = "magick"
  )
  plain_path <- write_gif(two_colour(40, 30))
  for (pixel_limit in list(NULL, 1e6)) read_snic_image(plain_path, max_image_pixels = pixel_limit)
  expect_identical(coalesced, 0L)
  read_snic_image(cases[[3]]$path, max_image_pixels = 1e6)
  expect_identical(coalesced, 1L)

  # Without a limit, a GIF the header walk cannot read is drawn on its
  # logical screen: an unknown extension label before the frame
  gif_bytes <- readBin(cases[[1]]$path, "raw", n = file.size(cases[[1]]$path))
  packed <- as.integer(gif_bytes[11])
  colour_table_end <- 13 + if (bitwAnd(packed, 0x80) > 0) 3 * 2^(bitwAnd(packed, 7) + 1) else 0
  unreadable_path <- write_test_bytes(c(gif_bytes[1:colour_table_end], as.raw(c(0x21, 0x02, 1, 0, 0)),
                                        gif_bytes[-(1:colour_table_end)]), ".gif")
  expect_null(read_image_header(unreadable_path))
  on_screen <- magick::image_info(read_snic_image(unreadable_path))
  expect_equal(c(on_screen$width, on_screen$height), c(40, 30))
  expect_error(read_snic_image(unreadable_path, max_image_pixels = 1e6),
               "must be a PNG, JPEG, GIF or BMP file")
})

test_that("an image whose file records a larger page is read at its own size", {
  skip_if_not_installed("magick")
  # ImageMagick records the page of a crop made without repage, in a caNv or
  # vpAg chunk depending on its version
  png_path <- tempfile(fileext = ".png")
  cropped <- magick::image_crop(magick::image_blank(400, 300, "steelblue"), "100x80+50+40", repage = FALSE)
  magick::image_write(cropped, png_path, format = "png")
  chunk_names <- png_chunk_names(readBin(png_path, "raw", n = file.size(png_path)))
  expect_true(any(c("caNv", "vpAg") %in% chunk_names))

  for (pixel_limit in list(NULL, 1e6)) {
    loaded <- load_image_for_snic(png_path, max_image_pixels = pixel_limit)
    expect_equal(c(loaded$width, loaded$height), c(100, 80))
    expect_equal(dim(loaded$array), c(80, 100, 3))
    embedded <- embedded_image_size(paste0('<image href="', encode_image_base64(png_path, pixel_limit), '"/>'))
    expect_equal(unname(embedded), c(100, 80))
  }
})

test_that("a PNG that records an offset is segmented from its own pixels", {
  skip_if_not_installed("magick")
  control_path <- tempfile(fileext = ".png")
  two_colours <- magick::image_append(c(magick::image_blank(20, 30, "red"), magick::image_blank(20, 30, "blue")))
  magick::image_write(two_colours, control_path, format = "png")
  control_bytes <- readBin(control_path, "raw", n = file.size(control_path))
  expect_identical(rawToChar(control_bytes[13:16]), "IHDR")
  control_array <- load_image_for_snic(control_path)$array
  expect_gt(length(unique(as.vector(control_array))), 1)

  # An oFFs chunk in pixels after IHDR; a negative offset is stored in two's complement
  for (offset in list(c(10, 5), c(-10, -5))) {
    offset_chunk <- png_chunk("oFFs", c(big_endian_32(offset[1] %% 2^32), big_endian_32(offset[2] %% 2^32),
                                        as.raw(0)))
    offset_path <- write_test_bytes(c(control_bytes[1:33], offset_chunk, control_bytes[-(1:33)]), ".png")
    expect_true("oFFs" %in% png_chunk_names(readBin(offset_path, "raw", n = file.size(offset_path))))
    for (pixel_limit in list(NULL, 1e6)) {
      expect_identical(load_image_for_snic(offset_path, max_image_pixels = pixel_limit)$array,
                       load_image_for_snic(control_path, max_image_pixels = pixel_limit)$array)
      pixels <- magick::image_data(read_snic_image(offset_path, max_image_pixels = pixel_limit), "rgb")
      expect_identical(as.integer(pixels[, 1, 1]), c(255L, 0L, 0L))
      expect_identical(as.integer(pixels[, 40, 30]), c(0L, 0L, 255L))
    }
  }
})

# ============================================================================
# generate_puzzle() and render_puzzle_svg()
# ============================================================================

test_that("generate_puzzle reduces a SNIC image to max_image_pixels", {
  skip_if_not_installed("snic")
  skip_if_not_installed("magick")
  skip_if_not_installed("base64enc")
  jpeg_path <- write_test_image("jpeg", 60, 40, "goldenrod")

  capped <- generate_puzzle(type = "snic", grid = 6, size = c(40, 60), seed = 42,
                            image_path = jpeg_path, max_image_pixels = 600,
                            save_files = FALSE)
  expect_equal(capped$parameters$max_image_pixels, 600)
  capped_size <- embedded_image_size(capped$svg_content)
  expect_lte(prod(capped_size), 600)

  uncapped <- generate_puzzle(type = "snic", grid = 6, size = c(40, 60), seed = 42,
                              image_path = jpeg_path, save_files = FALSE)
  expect_null(uncapped$parameters$max_image_pixels)
  expect_equal(unname(embedded_image_size(uncapped$svg_content)), c(60, 40))

  rerendered <- render_puzzle_svg(uncapped, image_path = jpeg_path, max_image_pixels = 600)
  expect_lte(prod(embedded_image_size(rerendered)), 600)
  render_error <- expect_error(
    render_puzzle_svg(uncapped, image_path = jpeg_path, max_image_pixels = 0),
    "max_image_pixels"
  )
  expect_identical(as.character(conditionCall(render_error)[[1]]), "render_puzzle_svg")

  # The pieces are cut from the reduced image as well
  pieces_result <- generate_pieces_internal(type = "snic", seed = 42, grid = 6,
                                            size = c(40, 60), image_path = jpeg_path,
                                            max_image_pixels = 600)
  segmented_pixels <- pieces_result$parameters$image_width * pieces_result$parameters$image_height
  expect_lte(segmented_pixels, 600)
})

test_that("generate_puzzle checks max_image_pixels for SNIC puzzles", {
  skip_if_not_installed("snic")
  argument_error <- expect_error(
    generate_puzzle(type = "snic", grid = 6, size = c(40, 60), seed = 42,
                    max_image_pixels = 0, save_files = FALSE),
    "max_image_pixels"
  )
  # The error names the function the user called
  expect_identical(as.character(conditionCall(argument_error)[[1]]), "generate_puzzle")
})
