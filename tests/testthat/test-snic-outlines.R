# Tests for the cuts and outlines of SNIC pieces (R/snic_outlines.R)

island <- matrix(1L, 12, 12)
island[5:8, 5:8] <- 2L
diagonal <- matrix(1L, 12, 12)
diagonal[3:4, 3:4] <- 2L
diagonal[5:9, 5:9] <- 2L
crossing <- matrix(1L, 12, 12)
crossing[1:6, 7:12] <- 2L
crossing[7:12, 1:6] <- 2L
quarters <- matrix(rep(c(1L, 3L, 2L, 4L), each = 6), 12, 12)
quarters[1:6, ] <- rep(c(1L, 2L), each = 36)
quarters[7:12, ] <- rep(c(3L, 4L), each = 36)
twice <- matrix(rep(1:2, each = 72), 12, 12)
twice[5:8, 5:8] <- 3L

# Jagged regions: each pixel belongs to the nearest of some points, with noise
jagged_labels <- function(n_rows, n_cols, n_regions, noise) {
  wave <- function(k) (sin(k * 12.9898) * 43758.5453) %% 1
  center_rows <- wave(seq_len(n_regions)) * n_rows
  center_cols <- wave(100 + seq_len(n_regions)) * n_cols
  pixel_rows <- as.vector(row(matrix(0, n_rows, n_cols)))
  pixel_cols <- as.vector(col(matrix(0, n_rows, n_cols)))
  shift <- noise * sin(pixel_rows * 1.7) * cos(pixel_cols * 1.3)
  distances <- outer(pixel_rows + shift, center_rows, "-")^2 +
    outer(pixel_cols - shift, center_cols, "-")^2
  matrix(max.col(-distances, ties.method = "first"), n_rows, n_cols)
}

label_matrices <- list(
  one = matrix(1L, 8, 8), island = island, diagonal = diagonal, crossing = crossing,
  quarters = quarters, twice = twice, jagged = jagged_labels(60, 45, 14, 3)
)

# Number of pieces each point of a fine grid lies in, from the SVG paths alone
count_covering_pieces <- function(pieces, size, n_points = 30) {
  grid_points <- expand.grid(
    x = (seq_len(n_points) - 0.4871) / n_points * size[2],
    y = (seq_len(n_points) - 0.5129) / n_points * size[1]
  )
  covering <- integer(nrow(grid_points))
  for (piece in pieces) {
    outline <- svg_path_to_polygon(piece$path, bezier_resolution = 20)
    winding <- integer(nrow(grid_points))
    for (part in split(outline, outline$subpath)) {
      following <- c(seq_len(nrow(part))[-1], 1)
      for (k in seq_len(nrow(part))) {
        y1 <- part$y[k]
        y2 <- part$y[following[k]]
        if (y1 == y2) next
        spans <- (y1 <= grid_points$y) != (y2 <= grid_points$y)
        crossing_x <- part$x[k] + (grid_points$y - y1) * (part$x[following[k]] - part$x[k]) / (y2 - y1)
        winding <- winding + ifelse(spans & crossing_x > grid_points$x, sign(y2 - y1), 0)
      }
    }
    covering <- covering + abs(winding)
  }
  covering
}

test_that("distance_to_segment works for one segment, many segments and points", {
  expect_equal(distance_to_segment(c(0, 2, 5), c(1, -3, 4), 0, 0, 2, 0), c(1, 3, 5))
  expect_equal(distance_to_segment(0, 1, c(0, 3), c(0, 1), c(2, 6), c(0, 1)), c(1, 3))
  expect_equal(distance_to_segment(c(3, 0), c(4, 0), 0, 0, 0, 0), c(5, 0))
})

test_that("segments_meet ignores a common end but nothing else", {
  meet <- function(a, b) segments_meet(a[1], a[2], a[3], a[4], b[1], b[2], b[3], b[4])
  expect_true(meet(c(0, 0, 2, 2), c(0, 2, 2, 0)))
  expect_false(meet(c(0, 0, 2, 2), c(2, 2, 3, 0)))
  expect_false(meet(c(0, 0, 1, 0), c(0, 1, 1, 1)))
  # An end on the other segment, overlap along a line, the same segment
  expect_true(meet(c(0, 0, 2, 0), c(1, 0, 1, 5)))
  expect_true(meet(c(0, 0, 2, 0), c(0, 0, 1, 0)))
  expect_true(meet(c(0, 0, 2, 0), c(2, 0, 0, 0)))
  # Beside each other on one line
  expect_false(meet(c(0, 0, 1, 0), c(1, 0, 2, 0)))
})

test_that("number_connected_regions separates parts that touch at a corner only", {
  expect_equal(max(number_connected_regions(island)), 2)
  expect_equal(max(number_connected_regions(crossing)), 4)
  spiral <- matrix(1L, 5, 5)
  spiral[2, 1:4] <- 2L
  spiral[4, 2:5] <- 2L
  expect_equal(max(number_connected_regions(spiral)), 3)
})

test_that("clean_snic_regions merges small and enclosed regions only when asked", {
  expect_equal(unique(as.vector(clean_snic_regions(island, merge_small = TRUE))), 1)
  expect_equal(clean_snic_regions(island, merge_small = FALSE), island)

  speck <- quarters
  speck[1, 12] <- 5L
  expect_equal(clean_snic_regions(speck, merge_small = TRUE), quarters)
  expect_equal(clean_snic_regions(speck, merge_small = FALSE), speck)
})

test_that("clean_snic_regions leaves one connected region per label", {
  for (labels in label_matrices) {
    for (merge_small in c(TRUE, FALSE)) {
      cleaned <- clean_snic_regions(labels, merge_small)
      expect_true(all(cleaned %in% labels))
      expect_equal(max(number_connected_regions(cleaned)), length(unique(as.vector(cleaned))))
    }
  }
})

test_that("traced outlines have the area of their regions", {
  for (labels in label_matrices) {
    cleaned <- clean_snic_regions(labels, merge_small = FALSE)
    traced <- trace_snic_cuts(cleaned)
    lines <- lapply(traced$cuts, `[[`, "points")
    areas <- vapply(traced$outlines, function(outline) signed_area(outline_points(outline, lines)), 1)
    outline_labels <- vapply(traced$outlines, `[[`, 1, "label")
    expect_equal(as.vector(tapply(areas, outline_labels, sum)), as.vector(table(cleaned)))

    # A cut between two regions is used once in each direction, a border cut once
    uses <- table(factor(unlist(lapply(traced$outlines, `[[`, "cuts")), seq_along(traced$cuts)))
    on_border <- vapply(traced$cuts, function(cut) cut$label_b < 0, TRUE)
    expect_equal(as.vector(uses), ifelse(on_border, 1L, 2L))
  }
})

test_that("pieces cover the puzzle without overlapping, for every cut style", {
  size <- c(120, 90)
  for (name in names(label_matrices)) {
    for (cut_style in names(snic_cut_tolerances)) {
      for (merge_small in c(TRUE, FALSE)) {
        built <- suppressWarnings(build_snic_pieces(label_matrices[[name]], size, seed = 42,
                                   cut_style = cut_style, merge_small = merge_small))
        covering <- count_covering_pieces(built$pieces, size)
        expect_true(all(covering == 1), info = paste(name, cut_style, merge_small))
      }
    }
  }
})

test_that("simplified cuts and tabs do not meet other cuts", {
  labels <- clean_snic_regions(jagged_labels(60, 45, 20, 8))
  traced <- trace_snic_cuts(labels)
  # Dropping all detail makes cuts cross, unless they get some of it back
  chords <- lapply(traced$cuts, function(cut) cut$points[c(1, nrow(cut$points)), ])
  expect_gt(NROW(find_meeting_segments(lines_to_segments(chords))), 0)
  for (tolerance in c(0, 2, Inf)) {
    lines <- simplify_snic_cuts(traced, c(1, 1), tolerance)
    expect_equal(NROW(find_meeting_segments(lines_to_segments(lines))), 0)
  }

  cuts <- Map(function(cut, points) {
    list(cell_a = cut$label_a, cell_b = cut$label_b, points = points)
  }, traced$cuts, lines)
  cuts <- add_snic_tabs(cuts, piece_side = 14, seed = 42, tabsize = 10, jitter = 2)
  expect_true(any(!is.na(vapply(cuts, `[[`, 1L, "tab_segment"))))
  drawn <- lapply(cuts, function(cut) {
    path <- sprintf("M %.4f %.4f %s", cut$points[1, 1], cut$points[1, 2], cut$forward)
    as.matrix(svg_path_to_polygon(path, bezier_resolution = 40)[, c("x", "y")])
  })
  expect_equal(NROW(find_meeting_segments(lines_to_segments(drawn))), 0)
})

test_that("both sides of a cut have the same path, forwards and backwards", {
  built <- build_snic_pieces(label_matrices$jagged, c(120, 90), seed = 42)
  for (edge in built$edge_map) {
    forward <- svg_path_to_polygon(sprintf("M %f %f %s", edge$start[1], edge$start[2], edge$forward))
    reverse <- svg_path_to_polygon(sprintf("M %f %f %s", edge$end[1], edge$end[2], edge$reverse))
    expect_equal(as.matrix(forward[c("x", "y")]), as.matrix(reverse[rev(seq_len(nrow(reverse))), c("x", "y")]),
                 tolerance = 1e-3, ignore_attr = TRUE)
  }
})

test_that("neighbours that share two cuts are listed once, with both cuts", {
  built <- build_snic_pieces(twice, c(90, 90), seed = 42, cut_style = "straight", merge_small = FALSE)
  inner <- built$adjacency[built$adjacency$cell_b > 0, ]
  expect_equal(nrow(inner), 3)
  expect_false(anyDuplicated(inner[, c("cell_a", "cell_b")]) > 0)
  halves <- built$pieces[[1]]$edge_segments[["2"]]$path
  expect_equal(lengths(regmatches(halves, gregexpr("M", halves))), 2)
})

test_that("an enclosed piece leaves a hole that is drawn as one", {
  built <- build_snic_pieces(island, c(90, 90), seed = 42, merge_small = FALSE)
  expect_length(built$pieces, 2)
  outline <- svg_path_to_polygon(built$pieces[[1]]$path)
  expect_equal(unique(outline$subpath), 1:2)
  expect_s3_class(piece_outline_grob(outline, grid::gpar()), "pathgrob")
  expect_s3_class(piece_outline_grob(outline[outline$subpath == 1, ], grid::gpar()), "polygon")
  # Its centre lies in the piece, not in the hole
  center <- built$pieces[[1]]$center
  expect_false(all(center > 30 & center < 60))
})

test_that("tab_meets_itself finds crossings and near touches", {
  open_tab <- rbind(c(0, 0), c(4, 0), c(3, 3), c(7, 3), c(6, 0), c(10, 0))
  crossed_tab <- rbind(c(0, 0), c(6, 0), c(3, 3), c(7, 3), c(4, 0), c(10, 0))
  narrow_tab <- rbind(c(0, 0), c(4.95, 0), c(3, 3), c(7, 3), c(5.05, 0), c(10, 0))

  expect_false(tab_meets_itself(open_tab, 0.2))
  expect_true(tab_meets_itself(crossed_tab, 0.2))
  expect_true(tab_meets_itself(narrow_tab, 0.2))
  expect_false(tab_meets_itself(narrow_tab, 0.05))
})

test_that("tabs do not cross themselves at extreme tab settings", {
  labels <- jagged_labels(60, 45, 20, 3)
  for (settings in list(c(6, 50), c(1, 20), c(60, 20), c(100, 100))) {
    built <- suppressWarnings(build_snic_pieces(labels, c(120, 90), seed = 42,
                                                tabsize = settings[1], jitter = settings[2]))
    cut_points <- lapply(built$edge_map, function(edge) {
      steps <- regmatches(edge$forward, gregexpr("[CL][^CL]*", edge$forward))[[1]]
      points <- rbind(edge$start)
      for (step in steps) {
        numbers <- as.numeric(strsplit(trimws(substring(step, 2)), " +")[[1]])
        end <- if (startsWith(step, "C")) {
          flatten_curves(points[nrow(points), ], step, n_steps = 40)[-1, ]
        } else {
          rbind(numbers)
        }
        points <- rbind(points, end)
      }
      points
    })
    expect_equal(NROW(find_meeting_segments(lines_to_segments(unname(cut_points)))), 0)
  }
})

test_that("enclosed regions join only up to the mean area", {
  framed <- matrix(1L, 40, 40)
  framed[6:35, 6:35] <- jagged_labels(30, 30, 9, 2) + 1L
  expect_gt(length(unique(as.vector(clean_snic_regions(framed, merge_small = TRUE)))), 5)

  # One enclosed region: 900 of 1600 pixels stay, 100 join
  large <- matrix(1L, 40, 40)
  large[6:35, 6:35] <- 2L
  expect_equal(clean_snic_regions(large, merge_small = TRUE), large)
  small <- matrix(1L, 40, 40)
  small[16:25, 16:25] <- 2L
  expect_equal(unique(as.vector(clean_snic_regions(small, merge_small = TRUE))), 1)

  # A group of two, each larger than a small region, together below the mean
  pair <- matrix(rep(c(10L, 20L), each = 800), 40, 40)
  pair[8:17, 4:8] <- 30L
  pair[8:17, 9:13] <- 40L
  expect_equal(sort(unique(as.vector(clean_snic_regions(pair, merge_small = TRUE)))), c(10, 20))
})

test_that("find_misplaced_cuts finds a hole outside its region or turned round", {
  traced <- trace_snic_cuts(island)
  lines <- lapply(traced$cuts, `[[`, "points")
  is_hole <- vapply(traced$outlines, function(outline) {
    signed_area(outline_points(outline, lines)) < 0
  }, TRUE)
  expect_equal(sum(is_hole), 1)
  expect_length(find_misplaced_cuts(traced, lines, is_hole), 0)

  hole_cut <- traced$outlines[[which(is_hole)]]$cuts
  outside <- lines
  outside[hole_cut] <- lapply(outside[hole_cut], `+`, 20)
  expect_true(all(hole_cut %in% find_misplaced_cuts(traced, outside, is_hole)))
  turned <- lines
  turned[hole_cut] <- lapply(turned[hole_cut], function(points) points[rev(seq_len(nrow(points))), ])
  expect_true(all(hole_cut %in% find_misplaced_cuts(traced, turned, is_hole)))
})

test_that("build_snic_pieces warns when few pieces or few tabs are left", {
  specks <- matrix(1L, 30, 30)
  specks[5, 5] <- 2L
  specks[15, 15] <- 3L
  specks[25, 25] <- 4L
  expect_warning(build_snic_pieces(specks, c(100, 100), seed = 1), "Merging left 1 piece of 4")
  expect_warning(build_snic_pieces(island, c(100, 100), seed = 1), "Merging left 1 piece of 2")
  expect_no_warning(build_snic_pieces(quarters, c(100, 100), seed = 1))
  expect_warning(build_snic_pieces(quarters, c(100, 100), seed = 1, min_tab_size = 200), "have a tab")
})
