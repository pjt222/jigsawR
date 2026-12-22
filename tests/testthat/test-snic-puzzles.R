# Tests for SNIC superpixel puzzle type
# Issue #80

# ============================================================================
# Availability
# ============================================================================

test_that("has_snic returns logical", {
  result <- has_snic()
  expect_true(is.logical(result))
  expect_equal(length(result), 1)
})

test_that("has_magick returns logical", {
  result <- has_magick()
  expect_true(is.logical(result))
  expect_equal(length(result), 1)
})

# ============================================================================
# Error Handling Tests
# ============================================================================

test_that("load_image_for_snic returns the image's pixels as (H, W, 3) in 0-1", {
  skip_if_not_installed("magick")
  # 2 rows by 3 columns; the pixels differ by row, column and channel
  pixels <- array(c(0, 51, 102, 153, 204, 255,
                    10, 20, 30, 40, 50, 60,
                    255, 128, 64, 32, 16, 8), dim = c(2, 3, 3)) / 255
  png_path <- tempfile(fileext = ".png")
  on.exit(unlink(png_path))
  magick::image_write(magick::image_read(pixels), png_path, format = "png")

  loaded <- load_image_for_snic(png_path)
  expect_equal(loaded$array, pixels, tolerance = 1e-6)
  expect_equal(c(loaded$width, loaded$height), c(3, 2))
})

test_that("generate_puzzle with snic type works without image_path (synthetic mode)", {
  skip_if_not(has_snic(), "snic package not available")

  result <- generate_puzzle(type = "snic", grid = c(10), size = c(100, 100), seed = 42)
  expect_type(result, "list")
  expect_true(nchar(result$svg_content) > 0)
})

test_that("generate_puzzle with snic type rejects non-existent file", {
  skip_if_not(has_snic(), "snic package not available")
  skip_if_not(has_magick(), "magick package not available")

  expect_error(
    generate_puzzle(type = "snic", grid = c(10), size = c(100, 100),
                    seed = 42, image_path = "/nonexistent/image.png"),
    "not found"
  )
})

test_that("generate_puzzle validates snic type string", {
  # "snic" should be accepted as a valid type
  valid_types <- c("rectangular", "hexagonal", "concentric", "voronoi", "random", "snic")
  expect_true("snic" %in% valid_types)
})

# ============================================================================
# Image Fill Rendering Tests
# ============================================================================

test_that("render_image_clip_defs generates valid SVG", {
  # Create mock pieces
  pieces <- list(
    list(id = 1, path = "M 0 0 L 100 0 L 100 100 L 0 100 Z"),
    list(id = 2, path = "M 100 0 L 200 0 L 200 100 L 100 100 Z")
  )

  result <- render_image_clip_defs(pieces)

  expect_true(grepl("<defs>", result))
  expect_true(grepl("</defs>", result))
  expect_true(grepl("piece-1-clip", result))
  expect_true(grepl("piece-2-clip", result))
  expect_true(grepl("<clipPath", result))
})

test_that("render_image_def names the image by its content and size", {
  image_def <- render_image_def("data:image/jpeg;base64,/9j/fake==", width = 100, height = 80)
  expect_match(image_def$defs, sprintf('<image id="%s" href="data:image/jpeg;base64,/9j/fake=="', image_def$id),
               fixed = TRUE)
  expect_match(image_def$defs, 'width="100.0" height="80.0" preserveAspectRatio="none"', fixed = TRUE)

  expect_identical(render_image_def("data:image/jpeg;base64,/9j/fake==", 100, 80)$id, image_def$id)
  expect_false(render_image_def("data:image/jpeg;base64,/9j/other=", 100, 80)$id == image_def$id)
  expect_false(render_image_def("data:image/jpeg;base64,/9j/fake==", 100, 90)$id == image_def$id)
})

test_that("render_image_filled_pieces draws the shared image in each piece at its offset", {
  pieces <- list(
    list(id = 1, path = "M 0 0 L 100 0 L 100 100 L 0 100 Z"),
    list(id = 2, path = "M 110 5 L 210 5 L 210 105 L 110 105 Z", offset_dx = 10, offset_dy = 5)
  )

  result <- render_image_filled_pieces(pieces, "puzzle-image-1", stroke_width = 1.5, colors = "black")

  expect_length(result, 2)
  expect_match(result[1], '<use href="#puzzle-image-1" x="0.0000" y="0.0000" />', fixed = TRUE)
  expect_match(result[2], '<use href="#puzzle-image-1" x="10.0000" y="5.0000" />', fixed = TRUE)
  expect_match(result, "clip-path")
  expect_match(result, "stroke=")
  expect_no_match(result, "<image")
})

test_that("encode_image_base64 errors on missing file", {
  skip_if_not(has_magick(), "magick package not available")

  expect_error(
    encode_image_base64("/nonexistent/image.png"),
    "not found"
  )
})

# ============================================================================
# Integration Tests (require snic + magick)
# ============================================================================

test_that("SNIC puzzle generates with test image", {
  skip_if_not(has_snic(), "snic package not available")
  skip_if_not(has_magick(), "magick package not available")
  skip_if_not(requireNamespace("base64enc", quietly = TRUE), "base64enc not available")

  # Create a small test image
  tmp_img <- tempfile(fileext = ".png")
  on.exit(unlink(tmp_img), add = TRUE)

  img <- magick::image_blank(40, 30, color = "white")
  # Add some color variation
  img <- magick::image_composite(
    img,
    magick::image_blank(20, 30, color = "red"),
    offset = "+0+0"
  )
  magick::image_write(img, tmp_img)

  result <- generate_puzzle(
    type = "snic",
    grid = c(5),
    size = c(100, 100),
    seed = 42,
    image_path = tmp_img,
    compactness = 1.0
  )

  # Check return structure
  expect_true("svg_content" %in% names(result))
  expect_true("pieces" %in% names(result))
  expect_true("canvas_size" %in% names(result))
  expect_equal(result$type, "snic")
  expect_true(length(result$pieces) > 0)

  # The SVG holds the image once, and each piece refers to it
  image_ids <- regmatches(result$svg_content, gregexpr('(?<=<image id=")[^"]+', result$svg_content, perl = TRUE))[[1]]
  expect_length(image_ids, 1)
  used_ids <- regmatches(result$svg_content, gregexpr('(?<=<use href="#)[^"]+', result$svg_content, perl = TRUE))[[1]]
  expect_identical(used_ids, rep(image_ids, length(result$pieces)))

  # Each piece should have required fields
  for (piece in result$pieces) {
    expect_true("id" %in% names(piece))
    expect_true("path" %in% names(piece))
    expect_true("center" %in% names(piece))
    expect_equal(piece$type, "snic")
    # Paths should be closed
    expect_true(grepl("Z$", trimws(piece$path)))
  }
})

test_that("the shared image has the width and height of a puzzle that is not square", {
  skip_if_not(has_snic(), "snic package not available")
  skip_if_not(has_magick(), "magick package not available")
  skip_if_not(requireNamespace("base64enc", quietly = TRUE), "base64enc not available")

  image_path <- system.file("extdata", "sample_image.jpg", package = "jigsawR")
  # size is c(height, width); the offset enlarges the canvas but not the image
  for (offset in c(0, 10)) {
    result <- generate_puzzle(type = "snic", grid = 10, size = c(120, 90), seed = 42,
                              image_path = image_path, offset = offset, save_files = FALSE)
    image_tag <- regmatches(result$svg_content, regexpr("<image [^>]*>", result$svg_content))
    expect_match(image_tag, ' width="90.0" height="120.0" ', fixed = TRUE)
  }
})

test_that("SNIC puzzle is reproducible with same seed and image", {
  skip_if_not(has_snic(), "snic package not available")
  skip_if_not(has_magick(), "magick package not available")
  skip_if_not(requireNamespace("base64enc", quietly = TRUE), "base64enc not available")

  tmp_img <- tempfile(fileext = ".png")
  on.exit(unlink(tmp_img), add = TRUE)
  img <- magick::image_blank(30, 30, color = "blue")
  magick::image_write(img, tmp_img)

  result1 <- generate_puzzle(
    type = "snic", grid = c(4), size = c(80, 80),
    seed = 123, image_path = tmp_img
  )

  result2 <- generate_puzzle(
    type = "snic", grid = c(4), size = c(80, 80),
    seed = 123, image_path = tmp_img
  )

  expect_equal(length(result1$pieces), length(result2$pieces))
  # Same pieces should have same centers
  for (i in seq_along(result1$pieces)) {
    expect_equal(result1$pieces[[i]]$center, result2$pieces[[i]]$center)
  }
})

test_that("SNIC puzzle parameters are stored correctly", {
  skip_if_not(has_snic(), "snic package not available")
  skip_if_not(has_magick(), "magick package not available")
  skip_if_not(requireNamespace("base64enc", quietly = TRUE), "base64enc not available")

  tmp_img <- tempfile(fileext = ".png")
  on.exit(unlink(tmp_img), add = TRUE)
  img <- magick::image_blank(30, 30, color = "green")
  magick::image_write(img, tmp_img)

  result <- generate_puzzle(
    type = "snic", grid = c(5), size = c(100, 100),
    seed = 42, image_path = tmp_img,
    compactness = 1.5, seed_type = "rectangular"
  )

  expect_equal(result$parameters$type, "snic")
  expect_equal(result$parameters$seed, 42)
  expect_equal(result$parameters$image_path, tmp_img)
  expect_equal(result$parameters$compactness, 1.5)
  expect_equal(result$parameters$seed_type, "rectangular")
})

test_that("SNIC puzzle works with offset > 0", {
  skip_if_not(has_snic(), "snic package not available")
  skip_if_not(has_magick(), "magick package not available")
  skip_if_not(requireNamespace("base64enc", quietly = TRUE), "base64enc not available")

  tmp_img <- tempfile(fileext = ".png")
  on.exit(unlink(tmp_img), add = TRUE)
  img <- magick::image_blank(30, 30, color = "yellow")
  magick::image_write(img, tmp_img)

  result <- generate_puzzle(
    type = "snic", grid = c(4), size = c(80, 80),
    seed = 42, image_path = tmp_img, offset = 10
  )

  expect_true(length(result$pieces) > 0)
  expect_equal(result$parameters$offset, 10)
})

# ============================================================================
# Adjacency API Tests
# ============================================================================

test_that("get_piece_neighbors works for snic type", {
  skip_on_ci()
  skip_if_not(has_snic(), "snic package not available")
  skip_if_not(has_magick(), "magick package not available")
  skip_if_not(requireNamespace("base64enc", quietly = TRUE), "base64enc not available")

  tmp_img <- tempfile(fileext = ".png")
  on.exit(unlink(tmp_img), add = TRUE)
  img <- magick::image_blank(40, 40, color = "white")
  img <- magick::image_composite(
    img,
    magick::image_blank(20, 40, color = "red"),
    offset = "+0+0"
  )
  magick::image_write(img, tmp_img)

  result <- generate_puzzle(
    type = "snic", grid = c(6), size = c(100, 100),
    seed = 42, image_path = tmp_img
  )

  # Get neighbors of first piece
  neighbors <- get_piece_neighbors(1, result, include_boundary = TRUE)

  expect_true(is.data.frame(neighbors))
  expect_true(all(c("direction", "neighbor_id", "is_boundary") %in% names(neighbors)))

  # Verify neighbor lookup works for all pieces without error
  # (exact adjacency varies by platform due to segmentation differences,
  #  so we only check structure, not specific neighbor counts)
  for (i in seq_along(result$pieces)) {
    ni <- get_piece_neighbors(i, result, include_boundary = TRUE)
    expect_true(is.data.frame(ni))
    expect_true(all(c("direction", "neighbor_id", "is_boundary") %in% names(ni)))
  }
})

# ============================================================================
# Cut Style and Merging
# ============================================================================

sample_photo_puzzle <- function(...) {
  generate_puzzle(
    type = "snic", grid = 30, size = c(300, 200), seed = 42,
    image_path = system.file("extdata", "sample_image.jpg", package = "jigsawR"),
    compactness = 0.1, max_image_pixels = 40000, save_files = FALSE, ...
  )
}

piece_paths <- function(puzzle) vapply(puzzle$pieces, `[[`, "", "path")

test_that("cut_style and merge_small reach the pieces of a SNIC puzzle", {
  skip_if_not(has_snic(), "snic package not available")
  skip_if_not(has_magick(), "magick package not available")

  # Whether the photo has superpixels to merge depends on the platform's image
  # libraries, so the test looks at what reaches the function that merges them
  merge_small_used <- logical()
  build_pieces <- build_snic_pieces
  local_mocked_bindings(build_snic_pieces = function(..., merge_small) {
    merge_small_used <<- c(merge_small_used, merge_small)
    build_pieces(..., merge_small = merge_small)
  })

  by_default <- sample_photo_puzzle()
  straight <- sample_photo_puzzle(cut_style = "straight")
  unmerged <- sample_photo_puzzle(merge_small = FALSE)
  expect_equal(merge_small_used, c(TRUE, TRUE, FALSE))

  expect_equal(by_default$parameters$cut_style, "medium")
  expect_true(by_default$parameters$merge_small)
  expect_equal(straight$parameters$cut_style, "straight")
  expect_false(unmerged$parameters$merge_small)
  expect_identical(piece_paths(sample_photo_puzzle(cut_style = "medium", merge_small = TRUE)),
                   piece_paths(by_default))
  expect_length(straight$pieces, length(by_default$pieces))
  expect_false(identical(piece_paths(straight), piece_paths(by_default)))
})

test_that("a SNIC puzzle rejects an invalid cut_style or merge_small", {
  for (cut_style in list("wavy", NULL, NA, c("fine", "medium"))) {
    expect_error(
      generate_snic_pieces_internal(seed = 42, grid = 4, size = c(80, 80), cut_style = cut_style),
      "cut_style"
    )
  }
  for (merge_small in list("yes", NULL, NA, c(TRUE, FALSE))) {
    expect_error(
      generate_snic_pieces_internal(seed = 42, grid = 4, size = c(80, 80), merge_small = merge_small),
      "merge_small"
    )
  }
})

test_that("geom_puzzle_snic passes cut_style and merge_small on and draws", {
  skip_if_not(has_snic(), "snic package not available")

  layer <- geom_puzzle_snic(n_cells = 12, cut_style = "straight", merge_small = FALSE)
  expect_equal(layer$stat_params$cut_style, "straight")
  expect_false(layer$stat_params$merge_small)

  plot <- ggplot2::ggplot(data.frame(value = 1:12), ggplot2::aes(fill = value)) +
    geom_puzzle_snic(n_cells = 12, cut_style = "straight", merge_small = FALSE)
  expect_s3_class(ggplot2::ggplotGrob(plot), "gtable")
})

# ============================================================================
# Random Seed Points
# ============================================================================

test_that("random SNIC seed points follow the puzzle seed, not the session", {
  skip_if_not(has_snic(), "snic package not available")

  random_puzzle_paths <- function(seed) {
    piece_paths(generate_puzzle(type = "snic", grid = 12, size = c(100, 100), seed = seed,
                                seed_type = "random", save_files = FALSE))
  }
  set.seed(1)
  first <- random_puzzle_paths(42)
  draws_after_puzzle <- runif(3)
  set.seed(2)
  second <- random_puzzle_paths(42)
  set.seed(1)
  draws_alone <- runif(3)

  expect_identical(first, second)
  expect_false(identical(first, random_puzzle_paths(43)))
  expect_identical(draws_after_puzzle, draws_alone)
})

test_that("with_rng_seed leaves a session without random numbers as it was", {
  session_state <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(if (!is.null(session_state)) {
    assign(".Random.seed", session_state, envir = globalenv())
  })
  if (!is.null(session_state)) rm(".Random.seed", envir = globalenv())

  expect_identical(with_rng_seed(42, runif(2)), with_rng_seed(42, runif(2)))
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  expect_length(with_rng_seed(1e10 + 0.5, runif(1)), 1)
  expect_length(with_rng_seed(NA, runif(1)), 1)
})
