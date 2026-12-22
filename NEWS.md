# jigsawR (development version)

## Bug Fixes

* SNIC puzzles made from an image follow the image. Before, the image was
  segmented from values that were too small and in the wrong places, so at the
  default compactness the pieces followed the seed grid. The same image and
  seed therefore give different pieces than earlier versions (#151)
* The pieces of an assembled SNIC puzzle fit together without overlaps or gaps:
  each cut is built once and shared by the two pieces beside it, and a tab is
  left out where it would come too close to another cut or cross itself. Very
  large tabs or a lot of jitter therefore give fewer tabs, with a warning when
  fewer than half of the cuts between pieces have one (#151)
* `generate_puzzle()` and `geom_puzzle_snic()` have two new arguments for SNIC
  puzzles, also in the Shiny app. `cut_style` sets how closely the cuts follow
  the picture: `"medium"` (default), `"fine"`, `"coarse"` or `"straight"`. With
  `merge_small = TRUE` (default), superpixels with less than a tenth of the
  mean area and superpixels enclosed by another one join a neighbour, so a
  puzzle can have fewer pieces than superpixels. An enclosed group of several
  superpixels stays when it is larger than the mean area. A warning says when
  fewer than half of the superpixels are left (#151)
* SNIC puzzles without `image_path` can differ from earlier versions, most of
  all with rectangular and diamond seed grids: short cuts have no tab, and at
  the default `cut_style` some cuts have another course (#151)
* SNIC puzzles with `seed_type = "random"` follow `seed`. Before, the seed
  points came from the session's random numbers, so the same `seed` gave
  different puzzles (#151)
* `parse_piles()` checks a range's bounds before building it. A range must
  start at 1 or above and fit in an integer. With a puzzle, a range beyond
  the piece count is an error; without one, a range may span at most 10,000
  pieces. Before, a short string such as `"1:100000"` could occupy
  `generate_puzzle()` for minutes (#145)
* With a puzzle, `parse_piles()` refuses an id that is not one of its pieces,
  and all groups of one string together may name at most `max(10 * n, 1000)`
  ids, `n` being the number of pieces (#145)
* Fusion strings cost less to resolve: `parse_piles()` resolves each keyword
  once per call, `parse_fusion()` validates the groups after merging them, and
  merging overlapping groups takes about linear instead of quadratic time
  (#145)
* The Shiny app limits the "Fuse Pieces" text to 1,000 characters, and
  "Download complete" builds the puzzle from the settings of the last Generate,
  as the preview does, instead of from the current grid, size, boundary,
  fusion and type-specific inputs (#145)
* `generate_puzzle()` has a new argument, `max_image_pixels`, for SNIC puzzles
  (default `NULL`, no limit). With a limit, the image's format and size are
  read from its header before it is decoded: only PNG, JPEG, GIF and BMP files
  are accepted, an image with more pixels is reduced to the limit before it is
  segmented and before it is embedded in the SVG, and an image with more than
  16 times the limit is refused. A baseline JPEG with a single scan is decoded
  at down to 1/8 of its width and height, so it may have up to 256 times the
  limit; with a limit below 65,536, a JPEG whose long side is more than the
  limit times its short side may be decoded at a larger scale, up to its full
  size. With a limit, a JPEG's IPTC metadata is not read, and a PNG's text and
  colour profile chunks are checked before it is decoded: a chunk that fails a
  check, compressed chunks beyond 64 KiB in total and text and colour profile
  chunks after the first 1,000 are left out, and a PNG with more than 100,000
  chunks is refused.
  `render_puzzle_svg()` takes the same argument for the embedded image (#145)
* SNIC puzzles use the first frame of a multi-frame image, such as an animated
  GIF, a multi-page TIFF or an icon file with several sizes, and draw a GIF's
  first frame on a canvas that covers both the GIF's logical screen and the
  frame. An image whose file records a page of another size, as ImageMagick
  writes after a crop, is used at its own size. Before, such images failed with a
  `dims` error,
  and `render_puzzle_svg()` embedded a single-frame GIF's frame without its
  canvas. Without a limit, that canvas is allocated however large. An image
  whose file records an offset, but no page of another size, is now segmented
  from its own pixels; before, a PNG or TIFF with such an offset in pixels was
  segmented from its pixels shifted by it (#145)
* The SVG of a SNIC puzzle made from an image holds the image once instead of
  once per piece, so it is much smaller. It looks the same in Chromium and
  in the PNG made from it. A piece copied out of the SVG needs the image
  definition as well
* The image embedded in a SNIC puzzle's SVG loses its metadata, such as a
  colour profile, when the metadata is larger than 1 MiB (#145)
* The Shiny app states its 5 MB upload limit and the accepted image formats
  next to the upload control, sets `shiny.maxRequestSize` to that limit,
  scales SNIC images with more than 1,000,000 pixels down to that size, and
  refuses images with more than 16,000,000 pixels, or single-scan baseline
  JPEGs with more than 256,000,000 (#145)

# jigsawR 0.4.0

## New Features

* **SNIC superpixel puzzle type** with image-aware boundary segmentation and
  synthetic mode for use without input images (#80)
* **Voronoi puzzle type** using Fermat spiral cell generation (#42)
* **Random shape puzzle type** via Delaunay triangulation (#41)
* **ggplot2 integration**: `geom_puzzle_rect()`, `geom_puzzle_hex()`,
  `geom_puzzle_conc()`, `geom_puzzle_vor()`, `geom_puzzle_rnd()`,
  `geom_puzzle_snic()` layer functions with `stat_puzzle()` and
  `theme_puzzle()` (#54)
* **Fusion rendering** for all puzzle types including voronoi and random,
  with `fusion_style` and `fusion_opacity` parameters (#68)
* **`fill_direction` parameter** for spatial color ordering across piece fills
* **`fill_palette` parameter** for ggpuzzle geom functions
* **`show_labels` parameter** for ggpuzzle label display
* **Min/max tab size constraints** for all puzzle types (#41, #42, #76)
* **Tabsize normalization** with unified formula and defaults across all
  puzzle types
* **Rcpp C++ optimizations** for Bezier curve computation and SVG path
  translation
* **RNG batch optimization** integrated into puzzle generators (#65)
* **Cached segment extraction** for ~40x faster coordinate parsing
* **Quarto documentation site** with dark mode toggle and gallery pages
  (#62, #69)

## Shiny Application

* Dark mode support with CSS contrast improvements
* SNIC puzzle type in navigation
* Nested accordion UI with slider enhancements (#75)
* Fusion styling updates without regeneration
* Voronoi and Random puzzle types in UI (#41, #42)
* Tab size constraint controls

## Bug Fixes

* Fixed blank PNG rendering in Quarto with `theme_puzzle()` addition
* Fixed Y-axis inversion for voronoi/random `fill_direction`
* Fixed fusion edge rendering with lower Bezier resolution for dashed edges
* Fixed missing boundary strokes and edge segment tracking for voronoi/random
* Fixed offset parameter wiring through geom functions
* Fixed blank images when `ggplot()` has no data
* Fixed gradient test compatibility with ggplot2 4.0 S7 objects
* Fixed PILES keyword tokenization and row/column piece lookups
* Fixed size parameter order standardized to `c(height, width)`
* Fixed `%||%` operator to use rlang
* Resolved 15 pre-existing test failures
* SNIC: handle non-matrix labels, platform-robust adjacency tests

## CI/CD

* Full R-CMD-check matrix: windows, macOS, ubuntu (release, devel, oldrel-1)
* Quarto site publishing workflow
* Shiny app deployment workflow
* RCDT archived package handled via `Remotes` field
* Increased CI timeout for oldrel-1 source compilation

## Documentation

* Quarto documentation site with API/ggpuzzle side-by-side tabsets
* Responsive SVG embedding with `htmltools`
* Gallery pages with fusion group examples
* README redesigned as attractive entry point (#63)
* GPL-3 license boilerplate expanded

## Internal

* Split `unified_renderer.R` into modular renderer files
* Consolidated duplicated code across tessellation puzzle types
* CRAN compliance remediation (#81-#85)
* Namespace cleanup and performance refactoring
* Test suite expanded to 2,200+ tests

# jigsawR 0.3.0

## Features

* Concentric ring puzzle type with configurable center shapes
* PILES notation (Puzzle Input Line Entry System) for piece fusion groups
* Noise-based fill patterns
* Individual piece extraction and export
* Repel layout for separated piece positioning

# jigsawR 0.2.0

## Features

* Hexagonal puzzle type with circular warping and edge truncation
* Gradient background support
* Seed-based deterministic generation

# jigsawR 0.1.0

## Initial Release

* Rectangular jigsaw puzzles with configurable grid dimensions
* `generate_puzzle()` unified API
* High-quality SVG output with configurable piece separation
* Shiny web application with live preview and PNG/SVG downloads
