# Tests for utility functions and helpers
# Updated to use current API (2025-12)

# =============================================================================
# DEPENDENCY CHECKING
# =============================================================================

test_that("check_app_dependencies runs without error", {
  result <- check_app_dependencies()
  expect_type(result, "logical")
  expect_length(result, 1)
})

test_that("check_conversion_tools runs without error", {
  # Should not crash (output depends on system configuration)
  expect_no_error(check_conversion_tools())
})

# =============================================================================
# GRADIENT BACKGROUND
# =============================================================================

test_that("create_gradient_circle_png creates output", {
  result <- create_gradient_circle_png(size = 200)

  # Function returns a ggplot object (S7 in ggplot2 4.0+, list-based before)
  expect_true(inherits(result, "gg") || is.list(result) || is.character(result))
})

# =============================================================================
# CONFIGURATION
# =============================================================================

test_that("get_puzzle_config returns valid config", {
  config <- get_puzzle_config()

  expect_type(config, "list")
  # Config should have default values
  expect_true(length(config) > 0)
})

test_that("config has independent stroke palette settings", {
  config <- get_puzzle_config()

  # Stroke palette settings should exist

  expect_true("stroke_color_type" %in% names(config$styling))
  expect_true("stroke_color" %in% names(config$styling))
  expect_true("stroke_palette" %in% names(config$styling))
  expect_true("stroke_palette_invert" %in% names(config$styling))

  # Verify default values
  expect_equal(config$styling$stroke_color_type, "solid")
  expect_equal(config$styling$stroke_palette, "viridis")
  expect_false(config$styling$stroke_palette_invert)
})

test_that("config has independent fill palette settings", {
  config <- get_puzzle_config()

  # Fill palette settings should exist
  expect_true("fill_type" %in% names(config$styling))
  expect_true("fill_color" %in% names(config$styling))
  expect_true("fill_palette" %in% names(config$styling))
  expect_true("fill_palette_invert" %in% names(config$styling))

  # Verify default values
  expect_equal(config$styling$fill_type, "solid")
  expect_equal(config$styling$fill_palette, "magma")
  expect_false(config$styling$fill_palette_invert)
})

test_that("config default palette is black for consistent stroke color", {
  config <- get_puzzle_config()

  # "black" is handled as special case, not in viridis palettes list
  expect_false("black" %in% config$colors$available_palettes)
  # default_palette should be "black" to match ggpuzzle default stroke color
  expect_equal(config$colors$default_palette, "black")
})

test_that("get_puzzle_colors returns color vector", {
  colors <- get_puzzle_colors(4, palette = "viridis")

  expect_type(colors, "character")
  expect_equal(length(colors), 4)
  # Should be valid hex colors
  expect_match(colors[1], "^#[0-9A-Fa-f]{6}")
})

# =============================================================================
# SVG PATH UTILITIES
# =============================================================================

test_that("parse_svg_path parses path commands", {
  path <- "M 0 0 L 10 10 C 20 20 30 30 40 40 Z"
  parsed <- parse_svg_path(path)

  expect_type(parsed, "list")
  expect_true(length(parsed) > 0)

  # Should have parsed M, L, C, Z commands
  types <- sapply(parsed, function(x) x$type)
  expect_true("M" %in% types)
  expect_true("L" %in% types)
})

test_that("parse_svg_path keeps its segment structure and edge cases", {
  parsed <- parse_svg_path(" M 1,2  C 1 2 3 4 5 6 7 8 9 10 11 12 L 3 4 A 5 6 0 1 0 7 8 Z ")
  expect_identical(
    parsed,
    list(
      list(type = "M", x = 1, y = 2),
      list(type = "C", cp1x = 1, cp1y = 2, cp2x = 3, cp2y = 4, x = 5, y = 6),
      list(type = "C", cp1x = 7, cp1y = 8, cp2x = 9, cp2y = 10, x = 11, y = 12),
      list(type = "L", x = 3, y = 4),
      list(type = "A", rx = 5, ry = 6, rotation = 0, large_arc = 1, sweep = 0,
           x = 7, y = 8),
      list(type = "Z")
    )
  )

  # No commands give an empty list; a lone Z gives one segment
  expect_identical(parse_svg_path(""), list())
  expect_identical(parse_svg_path("Z"), list(list(type = "Z")))

  # A cubic command without coordinates is an error, raised by seq()
  expect_error(parse_svg_path("M 0 0 C"), "wrong sign")
  empty_cubic_error <- tryCatch(parse_svg_path("M 0 0 C"), error = identity)
  expect_identical(deparse(conditionCall(empty_cubic_error)[[1]]), "seq.default")
})

test_that("reverse_path_segments reverses path direction", {
  path <- "M 0 0 L 10 0 L 10 10 Z"
  parsed <- parse_svg_path(path)
  reversed <- reverse_path_segments(parsed)

  # reverse_path_segments returns a path string, not a list
  expect_type(reversed, "character")
})

# =============================================================================
# PIECE COUNT FORMULAS
# =============================================================================

test_that("hexagonal piece count formula is correct", {
  # Formula: 3 * rings * (rings - 1) + 1
  # 1 ring = 1 piece (center only)
  # 2 rings = 7 pieces
  # 3 rings = 19 pieces
  # 4 rings = 37 pieces

  result_1 <- generate_puzzle(
    type = "hexagonal", grid = c(1), size = c(100), seed = 1, save_files = FALSE
  )
  expect_equal(length(result_1$pieces), 1)

  result_2 <- generate_puzzle(
    type = "hexagonal", grid = c(2), size = c(100), seed = 1, save_files = FALSE
  )
  expect_equal(length(result_2$pieces), 7)

  result_3 <- generate_puzzle(
    type = "hexagonal", grid = c(3), size = c(100), seed = 1, save_files = FALSE
  )
  expect_equal(length(result_3$pieces), 19)

  result_4 <- generate_puzzle(
    type = "hexagonal", grid = c(4), size = c(100), seed = 1, save_files = FALSE
  )
  expect_equal(length(result_4$pieces), 37)
})

test_that("concentric piece count formula matches hexagonal", {
  # Concentric uses same piece count formula as hexagonal
  result_3 <- generate_puzzle(
    type = "concentric", grid = c(3), size = c(100), seed = 1, save_files = FALSE
  )
  expect_equal(length(result_3$pieces), 19)
})

test_that("rectangular piece count is rows * cols", {
  result_2x3 <- generate_puzzle(
    type = "rectangular", grid = c(2, 3), size = c(100, 100), seed = 1, save_files = FALSE
  )
  expect_equal(length(result_2x3$pieces), 6)

  result_4x5 <- generate_puzzle(
    type = "rectangular", grid = c(4, 5), size = c(100, 100), seed = 1, save_files = FALSE
  )
  expect_equal(length(result_4x5$pieces), 20)
})

# =============================================================================
# EDGE CASE HANDLING
# =============================================================================

test_that("small rectangular puzzles work correctly", {
  # 2x2 puzzle (minimum supported size)
  result_2x2 <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    seed = 1234,
    save_files = FALSE
  )
  expect_equal(length(result_2x2$pieces), 4)
  expect_type(result_2x2$svg_content, "character")

  # 2x3 puzzle
  result_2x3 <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 3),
    seed = 1234,
    save_files = FALSE
  )
  expect_equal(length(result_2x3$pieces), 6)
  expect_type(result_2x3$svg_content, "character")
})

test_that("minimum hexagonal puzzle (1 ring) works", {
  result <- generate_puzzle(
    type = "hexagonal",
    grid = c(1),
    size = c(100),
    seed = 1234,
    save_files = FALSE
  )
  expect_equal(length(result$pieces), 1)
  expect_type(result$svg_content, "character")
})

test_that("large puzzles generate without error", {
  # 5x5 rectangular
  result_rect <- generate_puzzle(
    type = "rectangular",
    grid = c(5, 5),
    seed = 1234,
    save_files = FALSE
  )
  expect_equal(length(result_rect$pieces), 25)

  # 5 rings hexagonal = 61 pieces
  result_hex <- generate_puzzle(
    type = "hexagonal",
    grid = c(5),
    size = c(300),
    seed = 1234,
    save_files = FALSE
  )
  expect_equal(length(result_hex$pieces), 61)
})

# =============================================================================
# COLOR HANDLING
# =============================================================================

test_that("custom colors are applied to pieces", {
  custom_colors <- c("red", "blue", "green", "yellow")

  result <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    seed = 1234,
    colors = custom_colors,
    save_files = FALSE
  )

  svg <- result$svg_content
  expect_match(svg, "red")
  expect_match(svg, "blue")
  expect_match(svg, "green")
  expect_match(svg, "yellow")
})

test_that("palette colors are applied correctly", {
  result <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    seed = 1234,
    palette = "viridis",
    save_files = FALSE
  )

  svg <- result$svg_content
  # Viridis palette produces hex colors like #440154, #21918C, etc.
  expect_match(svg, "#[0-9A-Fa-f]{6}")
})

# =============================================================================
# CANVAS SIZE CALCULATION
# =============================================================================

test_that("canvas size is correct for complete puzzle", {
  result <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    size = c(200, 100),
    offset = 0,
    seed = 1234,
    save_files = FALSE
  )

  # Canvas should approximately match requested size
  expect_equal(result$canvas_size[1], 200, tolerance = 10)
  expect_equal(result$canvas_size[2], 100, tolerance = 10)
})

test_that("canvas size expands with offset", {
  result_compact <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    size = c(200, 100),
    offset = 0,
    seed = 1234,
    save_files = FALSE
  )

  result_separated <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    size = c(200, 100),
    offset = 20,
    seed = 1234,
    save_files = FALSE
  )

  # Separated canvas should be larger
  expect_gt(result_separated$canvas_size[1], result_compact$canvas_size[1])
  expect_gt(result_separated$canvas_size[2], result_compact$canvas_size[2])
})

# =============================================================================
# PARAMETER PRESERVATION
# =============================================================================

test_that("all parameters are preserved in result", {
  result <- generate_puzzle(
    type = "rectangular",
    grid = c(3, 4),
    size = c(300, 200),
    seed = 42,
    tabsize = 25,
    jitter = 5,
    offset = 10,
    palette = "magma",
    opacity = 0.8,
    stroke_width = 2.0,
    save_files = FALSE
  )

  params <- result$parameters
  expect_equal(params$seed, 42)
  expect_equal(params$grid, c(3, 4))
  expect_equal(params$size, c(300, 200))
  expect_equal(params$tabsize, 25)
  expect_equal(params$jitter, 5)
  expect_equal(params$offset, 10)
  expect_equal(params$palette, "magma")
  expect_equal(params$opacity, 0.8)
  expect_equal(params$stroke_width, 2.0)
})

# =============================================================================
# PALETTE INVERSION (Issue #45)
# =============================================================================

test_that("get_puzzle_colors with invert=FALSE returns normal order", {
  colors_normal <- get_puzzle_colors(4, palette = "magma", invert = FALSE)

  expect_type(colors_normal, "character")
  expect_equal(length(colors_normal), 4)
})

test_that("get_puzzle_colors with invert=TRUE reverses palette", {
  colors_normal <- get_puzzle_colors(4, palette = "magma", invert = FALSE)
  colors_inverted <- get_puzzle_colors(4, palette = "magma", invert = TRUE)

  # Colors should be in reverse order
  expect_equal(colors_inverted, rev(colors_normal))
})

test_that("palette inversion works for all valid palettes", {
  palettes <- c("viridis", "magma", "plasma", "inferno", "cividis", "mako", "rocket", "turbo")

  for (pal in palettes) {
    colors_normal <- get_puzzle_colors(5, palette = pal, invert = FALSE)
    colors_inverted <- get_puzzle_colors(5, palette = pal, invert = TRUE)

    expect_equal(colors_inverted, rev(colors_normal),
                 info = paste("Palette:", pal))
  }
})

test_that("black palette is not affected by inversion", {
  colors_normal <- get_puzzle_colors(4, palette = "black", invert = FALSE)
  colors_inverted <- get_puzzle_colors(4, palette = "black", invert = TRUE)

  # Black palette should be all #000000 regardless of inversion
  expect_equal(colors_normal, colors_inverted)
  expect_true(all(colors_normal == "#000000"))
})

test_that("generate_puzzle accepts palette_invert parameter", {
  result <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    seed = 42,
    palette = "magma",
    palette_invert = TRUE,
    save_files = FALSE
  )

  expect_type(result$svg_content, "character")
  expect_equal(result$parameters$palette_invert, TRUE)
})

test_that("palette_invert changes colors in SVG output", {
  # Generate with normal palette
  result_normal <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    seed = 42,
    palette = "viridis",
    palette_invert = FALSE,
    save_files = FALSE
  )

  # Generate with inverted palette
  result_inverted <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    seed = 42,
    palette = "viridis",
    palette_invert = TRUE,
    save_files = FALSE
  )

  # SVG content should differ due to color inversion
  expect_false(result_normal$svg_content == result_inverted$svg_content)
})

test_that("palette_invert works with hexagonal puzzles", {
  result <- generate_puzzle(
    type = "hexagonal",
    grid = c(2),
    size = c(100),
    seed = 42,
    palette = "plasma",
    palette_invert = TRUE,
    save_files = FALSE
  )

  expect_type(result$svg_content, "character")
  expect_equal(result$parameters$palette_invert, TRUE)
})

test_that("palette_invert works with concentric puzzles", {
  result <- generate_puzzle(
    type = "concentric",
    grid = c(2),
    size = c(100),
    seed = 42,
    palette = "rocket",
    palette_invert = TRUE,
    save_files = FALSE
  )

  expect_type(result$svg_content, "character")
  expect_equal(result$parameters$palette_invert, TRUE)
})

# ============================================================================
# fill_direction Tests
# ============================================================================

test_that("fill_direction parameter defaults to forward", {
  result <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    seed = 42,
    save_files = FALSE
  )

  expect_equal(result$parameters$fill_direction, "forward")
})

test_that("fill_direction reverse produces different SVG content", {
  result_forward <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    seed = 42,
    fill_palette = "viridis",
    fill_direction = "forward",
    save_files = FALSE
  )

  result_reverse <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    seed = 42,
    fill_palette = "viridis",
    fill_direction = "reverse",
    save_files = FALSE
  )

  # SVG content should differ due to color direction reversal
  expect_false(result_forward$svg_content == result_reverse$svg_content)
})

test_that("fill_direction works with hexagonal puzzles", {
  result <- generate_puzzle(
    type = "hexagonal",
    grid = c(2),
    size = c(100),
    seed = 42,
    fill_palette = "plasma",
    fill_direction = "reverse",
    save_files = FALSE
  )

  expect_type(result$svg_content, "character")
  expect_equal(result$parameters$fill_direction, "reverse")
})

test_that("fill_direction works with concentric puzzles", {
  result <- generate_puzzle(
    type = "concentric",
    grid = c(2),
    size = c(100),
    seed = 42,
    fill_palette = "rocket",
    fill_direction = "reverse",
    save_files = FALSE
  )

  expect_type(result$svg_content, "character")
  expect_equal(result$parameters$fill_direction, "reverse")
})

test_that("detect_puzzle_type correctly identifies puzzle types", {
  # Test rectangular
  rect_result <- generate_puzzle(
    type = "rectangular",
    grid = c(2, 2),
    seed = 42,
    save_files = FALSE
  )
  expect_equal(detect_puzzle_type(rect_result$pieces), "rectangular")

  # Test hexagonal
  hex_result <- generate_puzzle(
    type = "hexagonal",
    grid = c(2),
    size = c(100),
    seed = 42,
    save_files = FALSE
  )
  expect_equal(detect_puzzle_type(hex_result$pieces), "hexagonal")

  # Test concentric
  conc_result <- generate_puzzle(
    type = "concentric",
    grid = c(2),
    size = c(100),
    seed = 42,
    save_files = FALSE
  )
  expect_equal(detect_puzzle_type(conc_result$pieces), "concentric")
})

test_that("reorder_colors_for_direction forward returns unchanged colors", {
  colors <- c("#FF0000", "#00FF00", "#0000FF", "#FFFF00")
  # Create minimal mock pieces for rectangular puzzle
  pieces <- list(
    list(grid_pos = list(row = 1, col = 1)),
    list(grid_pos = list(row = 1, col = 2)),
    list(grid_pos = list(row = 2, col = 1)),
    list(grid_pos = list(row = 2, col = 2))
  )

  result <- reorder_colors_for_direction(colors, pieces, "forward")
  expect_equal(result, colors)
})

test_that("reorder_colors_for_direction reverse works for rectangular", {
  colors <- c("#FF0000", "#00FF00", "#0000FF", "#FFFF00")
  # Create minimal mock pieces for rectangular puzzle
  pieces <- list(
    list(grid_pos = list(row = 1, col = 1)),
    list(grid_pos = list(row = 1, col = 2)),
    list(grid_pos = list(row = 2, col = 1)),
    list(grid_pos = list(row = 2, col = 2))
  )

  result <- reorder_colors_for_direction(colors, pieces, "reverse")
  expect_equal(result, rev(colors))
})

test_that("reverse_colors_by_ring keeps center unchanged", {
  # 7 colors: 1 center + 6 ring1
  colors <- c("#CENTER", "#R1_1", "#R1_2", "#R1_3", "#R1_4", "#R1_5", "#R1_6")
  pieces <- list(
    list(ring_pos = list(ring = 0)),  # center
    list(ring_pos = list(ring = 1)),
    list(ring_pos = list(ring = 1)),
    list(ring_pos = list(ring = 1)),
    list(ring_pos = list(ring = 1)),
    list(ring_pos = list(ring = 1)),
    list(ring_pos = list(ring = 1))
  )

  result <- reverse_colors_by_ring(colors, pieces)

  # Center should stay the same
  expect_equal(result[1], "#CENTER")

  # Ring 1 should be reversed
  expect_equal(result[2:7], rev(colors[2:7]))
})
