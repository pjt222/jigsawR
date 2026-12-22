# SNIC Outlines
#
# Turns the label matrix of a SNIC segmentation into cut lines and pieces.
#
# A cut is the line between two junctions (points where three pieces, or two
# pieces and the border, meet). Every cut is built once and used by the pieces
# on both sides, so neighbours always fit. Cuts are simplified and given a tab
# only as far as they stay clear of each other, so pieces never overlap.
#
# Coordinates: a label matrix has rows (y, downwards) and columns (x). Grid
# points are pixel corners, from (0, 0) to (width, height).

# ============================================================================
# Regions
# ============================================================================

#' Largest deviation of a cut from the region's outline, for each cut style
#'
#' As a fraction of the side of a square with the mean area of a piece.
#' @noRd
snic_cut_tolerances <- c(fine = 0.05, medium = 0.1, coarse = 0.2, straight = Inf)

#' Smallest distance between a tab and another cut
#'
#' As a fraction of the side of a square with the mean area of a piece.
#' @noRd
snic_tab_clearance <- 0.03

#' Number the connected regions of a label matrix
#'
#' Pixels belong to one region when they have the same label and are connected
#' through their sides.
#'
#' @param labels Integer matrix of labels
#' @return Integer matrix of the same size, with regions numbered from 1
#' @noRd
number_connected_regions <- function(labels) {
  n_rows <- nrow(labels)
  # Runs of equal labels down each column
  run_starts <- rbind(TRUE, labels[-1, , drop = FALSE] != labels[-n_rows, , drop = FALSE])
  run_ids <- matrix(cumsum(run_starts), n_rows)
  parents <- seq_len(max(run_ids))

  if (ncol(labels) > 1) {
    left <- labels[, -ncol(labels)] == labels[, -1]
    links <- unique(cbind(run_ids[, -ncol(labels)][left], run_ids[, -1][left]))
    # Spread the smallest run number along the links until nothing changes
    repeat {
      smallest <- pmin(parents[links[, 1]], parents[links[, 2]])
      updated <- parents
      link_ends <- c(links[, 1], links[, 2], parents[links[, 1]], parents[links[, 2]])
      new_values <- rep(smallest, 4)
      descending <- order(new_values, decreasing = TRUE)
      updated[link_ends[descending]] <- pmin(updated[link_ends[descending]], new_values[descending])
      updated <- updated[updated]
      if (identical(updated, parents)) break
      parents <- updated
    }
  }
  matrix(match(parents, unique(parents))[run_ids], n_rows)
}

#' Length of the border between each pair of labels
#'
#' @param labels Integer matrix of labels, none of them negative
#' @return Data frame with label_a < label_b and n_sides, the number of pixel
#'   sides between them. The outside of the image has the label -1.
#' @noRd
count_shared_sides <- function(labels) {
  padded <- matrix(-1L, nrow(labels) + 2, ncol(labels) + 2)
  padded[seq_len(nrow(labels)) + 1, seq_len(ncol(labels)) + 1] <- labels
  first <- c(padded[-1, ], padded[, -1])
  second <- c(padded[-nrow(padded), ], padded[, -ncol(padded)])
  differs <- first != second
  label_a <- pmin(first[differs], second[differs])
  label_b <- pmax(first[differs], second[differs])
  # One number per pair keeps this fast for large images
  n_values <- max(labels) + 2
  pair_code <- (label_a + 1) * n_values + (label_b + 1)
  codes <- sort(unique(pair_code))
  data.frame(
    label_a = as.integer(codes %/% n_values - 1),
    label_b = as.integer(codes %% n_values - 1),
    n_sides = tabulate(match(pair_code, codes), length(codes))
  )
}

#' Widen the points where a region is connected only through a corner
#'
#' Where two pixels of one label touch at a corner only, a piece would be held
#' together by a single point. One pixel of the four changes its label.
#'
#' @param labels Integer matrix of labels
#' @return Integer matrix without such points
#' @noRd
widen_corner_contacts <- function(labels) {
  n_rows <- nrow(labels)
  n_cols <- ncol(labels)
  if (n_rows < 2 || n_cols < 2) return(labels)
  repeat {
    top_left <- labels[-n_rows, -n_cols]
    top_right <- labels[-n_rows, -1]
    bottom_left <- labels[-1, -n_cols]
    bottom_right <- labels[-1, -1]
    contacts <- which(
      (top_left == bottom_right & top_left != top_right & top_left != bottom_left) |
        (top_right == bottom_left & top_right != top_left & top_right != bottom_right)
    )
    if (length(contacts) == 0) return(labels)
    for (contact in contacts) {
      rows <- (contact - 1) %% (n_rows - 1) + 1:2
      cols <- (contact - 1) %/% (n_rows - 1) + 1:2
      block <- labels[rows, cols]
      # An earlier change may have removed this contact
      falling <- block[1, 1] == block[2, 2] && !(block[1, 1] %in% block[2:3])
      rising <- block[1, 2] == block[2, 1] && !(block[1, 2] %in% block[c(1, 4)])
      if (!falling && !rising) next
      touching <- if (falling) c(1L, 4L) else c(3L, 2L)
      others <- if (falling) c(3L, 2L) else c(1L, 4L)
      # A pixel only ever takes a smaller label, so this comes to an end
      if (max(block[others]) > block[touching[1]]) {
        block[others[which.max(block[others])]] <- block[touching[1]]
      } else {
        block[touching[2]] <- min(block[others])
      }
      labels[rows, cols] <- block
    }
  }
}

#' Prepare the labels of a segmentation for cutting
#'
#' Afterwards each label is one region connected through pixel sides, and no
#' two pixels of a region touch at a corner only. Parts of a region that are
#' cut off from its largest part always join a neighbour. With merge_small,
#' so do regions with less than a tenth of the mean area, and a region takes
#' in each region it encloses, and each group of regions it encloses that is
#' not larger than the mean area.
#'
#' @param labels Integer matrix of labels
#' @param merge_small Whether to merge small and enclosed regions
#' @return Integer matrix of labels, a subset of the ones given
#' @noRd
clean_snic_regions <- function(labels, merge_small = TRUE) {
  original_labels <- sort(unique(as.vector(labels)))
  codes <- matrix(match(labels, original_labels), nrow(labels))
  smallest_area <- 0.1 * length(codes) / length(original_labels)

  repeat {
    codes <- widen_corner_contacts(codes)
    regions <- number_connected_regions(codes)
    region_codes <- codes[match(seq_len(max(regions)), regions)]
    merged_codes <- merge_regions(region_codes, tabulate(regions), count_shared_sides(regions),
                                  if (merge_small) smallest_area else NULL)
    if (identical(merged_codes, region_codes)) break
    codes[] <- merged_codes[regions]
  }
  matrix(original_labels[codes], nrow(labels))
}

#' Merge connected regions
#'
#' @param region_codes Label of each region
#' @param region_sizes Number of pixels of each region
#' @param shared Data frame from count_shared_sides() for the region numbers
#' @param smallest_area Regions with fewer pixels, and enclosed regions, are
#'   merged; NULL to merge only the cut-off parts of a label
#' @return New label of each region
#' @noRd
merge_regions <- function(region_codes, region_sizes, shared, smallest_area = NULL) {
  merged_into <- seq_along(region_codes)
  absorb <- function(absorbed, around) {
    merged_into[merged_into %in% absorbed] <<- around
    region_sizes[around] <<- region_sizes[around] + sum(region_sizes[absorbed])
    region_sizes[absorbed] <<- 0
    ends <- cbind(shared$label_a, shared$label_b)
    ends[ends %in% absorbed] <- around
    differs <- ends[, 1] != ends[, 2]
    ends <- cbind(pmin(ends[, 1], ends[, 2]), pmax(ends[, 1], ends[, 2]))[differs, , drop = FALSE]
    pair <- paste(ends[, 1], ends[, 2])
    first <- !duplicated(pair)
    shared <<- data.frame(
      label_a = ends[first, 1], label_b = ends[first, 2],
      n_sides = as.vector(rowsum(shared$n_sides[differs], pair, reorder = FALSE))
    )
  }

  by_size <- order(region_codes, -region_sizes)
  cut_off <- by_size[duplicated(region_codes[by_size])]
  for (region in cut_off[order(region_sizes[cut_off])]) {
    absorb(region, longest_neighbor(shared, region))
  }

  if (!is.null(smallest_area)) {
    repeat {
      enclosed <- find_enclosed_labels(shared, region_sizes, 10 * smallest_area)
      if (!is.null(enclosed)) {
        absorb(enclosed$inside, enclosed$around)
        next
      }
      small <- which(region_sizes > 0 & region_sizes < smallest_area)
      if (length(small) == 0 || sum(region_sizes > 0) == 1) break
      region <- small[which.min(region_sizes[small])]
      absorb(region, longest_neighbor(shared, region))
    }
  }
  region_codes[merged_into]
}

#' The neighbour with the longest border to a region
#'
#' @param shared Data frame from count_shared_sides()
#' @param region The region
#' @return A region other than the outside, -1
#' @noRd
longest_neighbor <- function(shared, region) {
  touches <- shared[(shared$label_a == region | shared$label_b == region) & shared$label_a >= 0, ]
  others <- ifelse(touches$label_a == region, touches$label_b, touches$label_a)
  others[order(-touches$n_sides, others)][1]
}

#' Labels that can be reached from a label without passing another one
#'
#' @param neighbors List with the neighbours of each label, by its name
#' @param from The label to start from; part of the result
#' @param without The label not to pass
#' @return Vector of labels
#' @noRd
reachable_labels <- function(neighbors, from, without) {
  reached <- from
  frontier <- from
  while (length(frontier) > 0) {
    frontier <- unique(unlist(neighbors[as.character(frontier)], use.names = FALSE))
    frontier <- setdiff(frontier, c(reached, without))
    reached <- c(reached, frontier)
  }
  reached
}

#' Find a region that encloses others
#'
#' A group of neighbouring regions that is larger than largest_group stays: a
#' frame around the picture must not take in the whole picture.
#'
#' @param shared Data frame from count_shared_sides()
#' @param region_sizes Number of pixels of each region
#' @param largest_group Largest number of pixels of an enclosed group of
#'   several regions
#' @return NULL, or a list with around, the label of the enclosing region, and
#'   inside, a region or group of regions that can be reached from the border
#'   only through it
#' @noRd
find_enclosed_labels <- function(shared, region_sizes, largest_group) {
  all_labels <- setdiff(unique(c(shared$label_a, shared$label_b)), -1L)
  neighbors <- split(c(shared$label_b, shared$label_a), c(shared$label_a, shared$label_b))
  # An enclosing region leaves some label unreachable from the outside
  for (candidate in all_labels) {
    if (length(neighbors[[as.character(candidate)]]) < 2) next
    remaining <- setdiff(all_labels, c(candidate, reachable_labels(neighbors, -1L, candidate)))
    while (length(remaining) > 0) {
      group <- reachable_labels(neighbors, remaining[1], candidate)
      if (length(group) == 1 || sum(region_sizes[group]) <= largest_group) {
        return(list(around = candidate, inside = group))
      }
      remaining <- setdiff(remaining, group)
    }
  }
  NULL
}

# ============================================================================
# Tracing
# ============================================================================

#' Trace the cuts and the outlines of all regions
#'
#' @param labels Integer matrix from clean_snic_regions()
#' @return List with
#'   - cuts: list of cuts, each with label_a and label_b (-1 for the outside of
#'     the image; label_a < label_b otherwise) and points, a matrix of grid
#'     points from one junction to the next
#'   - outlines: list of closed outlines, each with label, cuts (indices, in
#'     clockwise order on screen) and forward (whether the cut is walked in its
#'     own direction). A region has one outline, plus one for each hole, which
#'     runs counterclockwise.
#' @noRd
trace_snic_cuts <- function(labels) {
  height <- nrow(labels)
  width <- ncol(labels)
  row_length <- width + 1
  padded <- matrix(-1L, height + 2, width + 2)
  padded[seq_len(height) + 1, seq_len(width) + 1] <- labels
  top_left <- padded[-(height + 2), -(width + 2)]
  top_right <- padded[-(height + 2), -1]
  bottom_left <- padded[-1, -(width + 2)]

  # Pixel sides between two labels, walked with the own label on the right
  point_id <- function(x, y) y * row_length + x + 1
  sides <- which(top_left[-1, , drop = FALSE] != top_right[-1, , drop = FALSE], arr.ind = TRUE)
  upper <- point_id(sides[, 2] - 1, sides[, 1] - 1)
  lower <- point_id(sides[, 2] - 1, sides[, 1])
  left_label <- top_left[-1, , drop = FALSE][sides]
  right_label <- top_right[-1, , drop = FALSE][sides]
  from <- c(lower, upper)
  to <- c(upper, lower)
  own <- c(right_label, left_label)
  other <- c(left_label, right_label)
  sides <- which(top_left[, -1, drop = FALSE] != bottom_left[, -1, drop = FALSE], arr.ind = TRUE)
  left <- point_id(sides[, 2] - 1, sides[, 1] - 1)
  right <- point_id(sides[, 2], sides[, 1] - 1)
  upper_label <- top_left[, -1, drop = FALSE][sides]
  lower_label <- bottom_left[, -1, drop = FALSE][sides]
  from <- c(from, left, right)
  to <- c(to, right, left)
  own <- c(own, lower_label, upper_label)
  other <- c(other, upper_label, lower_label)

  is_junction <- tabulate(from, row_length * (height + 1)) >= 3
  is_junction[point_id(c(0, width, 0, width), c(0, 0, height, height))] <- TRUE

  inside <- own != -1L
  from <- from[inside]
  to <- to[inside]
  own <- own[inside]
  other <- other[inside]

  # The side that continues the outline: same label, starting where this ends.
  # It is unique, because no region touches itself at a corner.
  label_index <- match(own, unique(own))
  n_points <- length(is_junction)
  next_side <- match(label_index * n_points + to, label_index * n_points + from)

  # Walk the closed outlines
  visited <- logical(length(from))
  walks <- list()
  for (start in order(own, from)) {
    if (visited[start]) next
    walk <- integer(256)
    n_walked <- 0L
    side <- start
    while (!visited[side]) {
      visited[side] <- TRUE
      n_walked <- n_walked + 1L
      if (n_walked > length(walk)) walk <- c(walk, integer(length(walk)))
      walk[n_walked] <- side
      side <- next_side[side]
    }
    walks[[length(walks) + 1]] <- walk[seq_len(n_walked)]
  }

  # An outline without a junction lies around a region with one neighbour.
  # Three of its points become junctions, for both sides alike.
  for (walk in walks) {
    if (!any(is_junction[from[walk]])) {
      thirds <- 1 + floor(length(walk) * c(0, 1, 2) / 3)
      is_junction[from[walk[thirds]]] <- TRUE
    }
  }

  to_points <- function(ids) cbind(x = (ids - 1) %% row_length, y = (ids - 1) %/% row_length)
  cuts <- list()
  cut_index <- new.env(parent = emptyenv())
  outlines <- lapply(walks, function(walk) {
    breaks <- which(is_junction[from[walk]])
    walk <- walk[c(breaks[1]:length(walk), seq_len(breaks[1] - 1))]
    breaks <- breaks - breaks[1] + 1
    ends <- c(breaks[-1] - 1, length(walk))
    walked <- lapply(seq_along(breaks), function(k) {
      cut_sides <- walk[breaks[k]:ends[k]]
      ids <- c(from[cut_sides], to[cut_sides[length(cut_sides)]])
      # A cut is named by its first or last side, whichever is smaller
      end_sides <- c(min(ids[1:2]), max(ids[1:2]), min(rev(ids)[1:2]), max(rev(ids)[1:2]))
      swap <- end_sides[1] > end_sides[3] ||
        (end_sides[1] == end_sides[3] && end_sides[2] > end_sides[4])
      cut_name <- paste(if (swap) end_sides[3:4] else end_sides[1:2], collapse = "-")
      index <- cut_index[[cut_name]]
      if (is.null(index)) {
        points <- to_points(ids)
        if (!starts_at_first_end(points)) points <- points[rev(seq_len(nrow(points))), , drop = FALSE]
        cut_labels <- c(own[cut_sides[1]], other[cut_sides[1]])
        if (cut_labels[2] != -1L) cut_labels <- sort(cut_labels)
        index <- length(cuts) + 1L
        cuts[[index]] <<- list(label_a = cut_labels[1], label_b = cut_labels[2], points = points)
        cut_index[[cut_name]] <- index
      }
      first_two <- to_points(ids[1:2])
      points <- cuts[[index]]$points
      list(cut = index, forward = all(points[1:2, ] == first_two))
    })
    list(
      label = own[walk[1]],
      cuts = vapply(walked, `[[`, integer(1), "cut"),
      forward = vapply(walked, `[[`, logical(1), "forward")
    )
  })
  list(cuts = cuts, outlines = outlines)
}

#' Whether a cut runs in its own direction
#'
#' The direction decides to which side the tab points. A cut starts at the end
#' whose pixel side comes first in this order: horizontal, seen from its left
#' end; vertical, from its top; horizontal, from its right; vertical, from its
#' bottom; then by row and column.
#'
#' @param points Matrix of grid points along the cut
#' @return TRUE or FALSE
#' @noRd
starts_at_first_end <- function(points) {
  n_points <- nrow(points)
  rank_of <- function(end_point, next_point) {
    step <- next_point - end_point
    side_class <- if (step[1] > 0) 0 else if (step[2] > 0) 1 else if (step[1] < 0) 2 else 3
    c(side_class, end_point[2], end_point[1])
  }
  first <- rank_of(points[1, ], points[2, ])
  last <- rank_of(points[n_points, ], points[n_points - 1, ])
  differs <- which(first != last)
  length(differs) == 0 || first[differs[1]] < last[differs[1]]
}

# ============================================================================
# Simplification
# ============================================================================

#' Simplify a line (Douglas-Peucker)
#'
#' @param points Matrix of points
#' @param tolerance Largest distance of a left-out point from the result
#' @return Indices of the kept points
#' @noRd
simplify_line <- function(points, tolerance) {
  kept <- c(1L, nrow(points))
  spans <- list(kept)
  while (length(spans) > 0) {
    span <- spans[[length(spans)]]
    spans[[length(spans)]] <- NULL
    farthest <- farthest_left_out(points, span[1], span[2])
    if (farthest$distance > tolerance) {
      kept <- c(kept, farthest$index)
      spans <- c(spans, list(c(span[1], farthest$index), c(farthest$index, span[2])))
    }
  }
  sort(kept)
}

#' The point between two points of a line that is farthest from their segment
#' @noRd
farthest_left_out <- function(points, first, last) {
  if (last - first < 2) return(list(index = NA_integer_, distance = 0))
  between <- (first + 1L):(last - 1L)
  distances <- distance_to_segment(
    points[between, 1], points[between, 2],
    points[first, 1], points[first, 2], points[last, 1], points[last, 2]
  )
  farthest <- which.max(distances)
  list(index = between[farthest], distance = distances[farthest])
}

#' Distance of points from segments
#' @noRd
distance_to_segment <- function(x, y, x1, y1, x2, y2) {
  length_squared <- (x2 - x1)^2 + (y2 - y1)^2
  position <- ((x - x1) * (x2 - x1) + (y - y1) * (y2 - y1)) / length_squared
  # A segment without length gives NaN; any position on it is the same point
  position[is.nan(position)] <- 0
  position <- pmin(pmax(position, 0), 1)
  sqrt((x - x1 - position * (x2 - x1))^2 + (y - y1 - position * (y2 - y1))^2)
}

#' Whether pairs of segments meet anywhere but at a common end
#'
#' All arguments are vectors of the same length: segment a runs from (ax1, ay1)
#' to (ax2, ay2), segment b likewise.
#' @noRd
segments_meet <- function(ax1, ay1, ax2, ay2, bx1, by1, bx2, by2) {
  side_of <- function(px, py, qx, qy, rx, ry) (qx - px) * (ry - py) - (qy - py) * (rx - px)
  b1_side <- side_of(ax1, ay1, ax2, ay2, bx1, by1)
  b2_side <- side_of(ax1, ay1, ax2, ay2, bx2, by2)
  a1_side <- side_of(bx1, by1, bx2, by2, ax1, ay1)
  a2_side <- side_of(bx1, by1, bx2, by2, ax2, ay2)
  # Rounding makes a point on a line come out slightly beside it
  rounding <- 1e-9 * (abs(ax2 - ax1) + abs(ay2 - ay1) + abs(bx2 - bx1) + abs(by2 - by1))^2
  on_segment <- function(side, px, py, qx, qy, rx, ry) {
    abs(side) <= rounding &
      (rx - px) * (rx - qx) + (ry - py) * (ry - qy) <= rounding &
      !(rx == px & ry == py) & !(rx == qx & ry == qy)
  }
  crosses <- ((b1_side > rounding & b2_side < -rounding) | (b1_side < -rounding & b2_side > rounding)) &
    ((a1_side > rounding & a2_side < -rounding) | (a1_side < -rounding & a2_side > rounding))
  same <- (ax1 == bx1 & ay1 == by1 & ax2 == bx2 & ay2 == by2) |
    (ax1 == bx2 & ay1 == by2 & ax2 == bx1 & ay2 == by1)
  crosses | same |
    on_segment(b1_side, ax1, ay1, ax2, ay2, bx1, by1) |
    on_segment(b2_side, ax1, ay1, ax2, ay2, bx2, by2) |
    on_segment(a1_side, bx1, by1, bx2, by2, ax1, ay1) |
    on_segment(a2_side, bx1, by1, bx2, by2, ax2, ay2)
}

#' Split lines into segments
#'
#' @param lines List of point matrices
#' @return Data frame with x1, y1, x2, y2 and line, the index of the line
#' @noRd
lines_to_segments <- function(lines) {
  n_segments <- vapply(lines, nrow, integer(1)) - 1L
  all_points <- do.call(rbind, lines)
  last_points <- cumsum(n_segments + 1L)
  starts <- setdiff(seq_len(nrow(all_points)), last_points)
  data.frame(
    x1 = all_points[starts, 1], y1 = all_points[starts, 2],
    x2 = all_points[starts + 1L, 1], y2 = all_points[starts + 1L, 2],
    line = rep(seq_along(lines), n_segments),
    position = sequence(n_segments)
  )
}

#' Find pairs of segments that meet anywhere but at a common end
#'
#' @param segments Data frame from lines_to_segments()
#' @return Matrix with two columns of row numbers
#' @noRd
find_meeting_segments <- function(segments) {
  x_min <- pmin(segments$x1, segments$x2)
  x_max <- pmax(segments$x1, segments$x2)
  y_min <- pmin(segments$y1, segments$y2)
  y_max <- pmax(segments$y1, segments$y2)
  # Sorted by their left end, the partners of a segment are a run after it
  sorted <- order(x_min)
  n_partners <- findInterval(x_max[sorted], x_min[sorted]) - seq_along(sorted)
  meeting <- list()
  # In blocks, so that the pairs of a large puzzle need not fit in memory
  blocks <- split(seq_along(sorted), cumsum(as.numeric(n_partners)) %/% 1e6)
  for (block in blocks) {
    first <- rep(block, n_partners[block])
    second <- first + sequence(n_partners[block])
    first <- sorted[first]
    second <- sorted[second]
    near <- y_min[first] <= y_max[second] & y_min[second] <= y_max[first]
    first <- first[near]
    second <- second[near]
    meets <- segments_meet(
      segments$x1[first], segments$y1[first], segments$x2[first], segments$y2[first],
      segments$x1[second], segments$y1[second], segments$x2[second], segments$y2[second]
    )
    meeting[[length(meeting) + 1]] <- cbind(first[meets], second[meets])
  }
  do.call(rbind, meeting)
}

#' Signed area of a closed line, positive when clockwise on screen
#' @noRd
signed_area <- function(points) {
  following <- c(seq_len(nrow(points))[-1], 1L)
  sum(points[, 1] * points[following, 2] - points[following, 1] * points[, 2]) / 2
}

#' Whether a point lies inside a closed line
#' @noRd
is_inside_line <- function(point, line_points) {
  following <- c(seq_len(nrow(line_points))[-1], 1L)
  y1 <- line_points[, 2]
  y2 <- line_points[following, 2]
  spans <- (y1 > point[2]) != (y2 > point[2])
  x1 <- line_points[spans, 1]
  x2 <- line_points[following, 1][spans]
  crossing_x <- x1 + (point[2] - y1[spans]) * (x2 - x1) / (y2[spans] - y1[spans])
  sum(crossing_x > point[1]) %% 2 == 1
}

#' Points of an outline, without repeating the first one
#'
#' @param outline An outline from trace_snic_cuts()
#' @param lines List with the points of each cut
#' @noRd
outline_points <- function(outline, lines) {
  do.call(rbind, lapply(seq_along(outline$cuts), function(k) {
    points <- lines[[outline$cuts[k]]]
    if (!outline$forward[k]) points <- points[rev(seq_len(nrow(points))), , drop = FALSE]
    points[-nrow(points), , drop = FALSE]
  }))
}

#' Find the outlines that run the wrong way or are not nested properly
#'
#' Together with cuts that meet only at common ends, this makes the outlines a
#' partition: each point of the image lies in exactly one piece.
#'
#' @param traced List from trace_snic_cuts()
#' @param lines List with the points of each cut
#' @param is_hole Whether each outline is a hole
#' @return Indices of the cuts of these outlines, or an empty vector
#' @noRd
find_misplaced_cuts <- function(traced, lines, is_hole) {
  polygons <- lapply(traced$outlines, outline_points, lines = lines)
  areas <- vapply(polygons, signed_area, numeric(1))
  misplaced <- which(ifelse(is_hole, -areas, areas) <= 0)

  # A hole lies inside its region's outer outline and outside its other holes
  outline_labels <- vapply(traced$outlines, `[[`, numeric(1), "label")
  for (hole in which(is_hole)) {
    for (index in setdiff(which(outline_labels == outline_labels[hole]), hole)) {
      if (is_inside_line(polygons[[hole]][1, ], polygons[[index]]) == is_hole[index]) {
        misplaced <- c(misplaced, hole, index)
      }
    }
  }
  unique(unlist(lapply(traced$outlines[misplaced], `[[`, "cuts")))
}

#' Simplify all cuts without letting them meet
#'
#' Where simplified cuts meet, they get back points of the pixel outline, one
#' at a time and only there. On the pixel outline itself no two cuts meet, so
#' this always comes to an end.
#'
#' @param traced List from trace_snic_cuts()
#' @param scale c(x, y): size of a pixel in mm
#' @param tolerance Largest deviation from the pixel outline in mm, or Inf
#' @return List with the points of each cut in mm
#' @noRd
simplify_snic_cuts <- function(traced, scale, tolerance) {
  full_lines <- lapply(traced$cuts, function(cut) {
    cbind(cut$points[, 1] * scale[1], cut$points[, 2] * scale[2])
  })
  is_hole <- vapply(traced$outlines, function(outline) {
    signed_area(outline_points(outline, full_lines)) < 0
  }, logical(1))
  kept <- lapply(full_lines, simplify_line, tolerance = tolerance)
  lines <- Map(function(points, rows) points[rows, , drop = FALSE], full_lines, kept)

  repeat {
    segments <- lines_to_segments(lines)
    meeting <- find_meeting_segments(segments)
    involved <- unique(as.vector(meeting))
    left_out <- lapply(seq_len(nrow(segments)), function(row) NULL)
    left_out[involved] <- lapply(involved, function(row) {
      cut_index <- segments$line[row]
      ends <- kept[[cut_index]][segments$position[row] + 0:1]
      farthest_left_out(full_lines[[cut_index]], ends[1], ends[2])
    })
    distance_of <- function(rows) vapply(left_out[rows], `[[`, numeric(1), "distance")
    additions <- list()
    if (length(involved) > 0) {
      # Of two segments that meet, the one farther from the pixel outline
      first_is_farther <- distance_of(meeting[, 1]) >= distance_of(meeting[, 2])
      rows <- unique(ifelse(first_is_farther, meeting[, 1], meeting[, 2]))
      additions <- Map(function(cut, point) c(cut, point$index), segments$line[rows], left_out[rows])
    } else {
      for (cut_index in find_misplaced_cuts(traced, lines, is_hole)) {
        ends <- kept[[cut_index]]
        options <- lapply(seq_len(length(ends) - 1), function(position) {
          farthest_left_out(full_lines[[cut_index]], ends[position], ends[position + 1])
        })
        distances <- vapply(options, `[[`, numeric(1), "distance")
        additions[[length(additions) + 1]] <- c(cut_index, options[[which.max(distances)]]$index)
      }
    }
    additions <- Filter(function(addition) !is.na(addition[2]), additions)
    if (length(additions) == 0) break
    for (addition in additions) {
      cut_index <- addition[1]
      kept[[cut_index]] <- sort(unique(c(kept[[cut_index]], addition[2])))
      lines[[cut_index]] <- full_lines[[cut_index]][kept[[cut_index]], , drop = FALSE]
    }
  }
  lines
}

# ============================================================================
# Tabs
# ============================================================================

#' Points along an SVG path of cubic curves
#'
#' @param start c(x, y) where the path starts
#' @param path Path that consists of absolute C commands
#' @param n_steps Number of straight steps per curve
#' @return Matrix of points, starting with start
#' @noRd
flatten_curves <- function(start, path, n_steps = 20) {
  numbers <- as.numeric(strsplit(trimws(gsub("[C ]+", " ", path)), " ")[[1]])
  controls <- rbind(start, matrix(numbers, ncol = 2, byrow = TRUE))
  steps <- seq_len(n_steps) / n_steps
  curves <- lapply(seq(1, nrow(controls) - 1, by = 3), function(first) {
    outer((1 - steps)^3, controls[first, ]) +
      outer(3 * steps * (1 - steps)^2, controls[first + 1, ]) +
      outer(3 * steps^2 * (1 - steps), controls[first + 2, ]) +
      outer(steps^3, controls[first + 3, ])
  })
  points <- rbind(start, do.call(rbind, curves))
  dimnames(points) <- NULL
  points
}

#' Whether a tab crosses or nearly touches itself
#'
#' @param tab_points Points along the tab
#' @param smallest_gap Smallest distance between two parts of the tab
#' @return TRUE or FALSE
#' @noRd
tab_meets_itself <- function(tab_points, smallest_gap) {
  if (NROW(find_meeting_segments(lines_to_segments(list(tab_points)))) > 0) return(TRUE)
  along <- cumsum(c(0, sqrt(rowSums(diff(tab_points)^2))))
  # Points that are close along the tab are close in any case
  far_along <- outer(along, along, function(a, b) b - a > 4 * smallest_gap)
  any(as.matrix(stats::dist(tab_points))[far_along] < smallest_gap)
}

#' Whether a tab stays clear of all other cuts
#'
#' @param tab_points Points along the tab, from one end of its segment to the
#'   other
#' @param segments Matrix with columns x1, y1, x2, y2: all other segments
#' @param clearance Smallest distance between the tab and another segment, away
#'   from the ends of the tab
#' @return TRUE or FALSE
#' @noRd
tab_is_clear <- function(tab_points, segments, clearance) {
  n_points <- nrow(tab_points)
  near <- pmin(segments[, 1], segments[, 3]) <= max(tab_points[, 1]) + clearance &
    pmax(segments[, 1], segments[, 3]) >= min(tab_points[, 1]) - clearance &
    pmin(segments[, 2], segments[, 4]) <= max(tab_points[, 2]) + clearance &
    pmax(segments[, 2], segments[, 4]) >= min(tab_points[, 2]) - clearance
  if (!any(near)) return(TRUE)
  others <- segments[near, , drop = FALSE]
  n_others <- nrow(others)
  tab_index <- rep(seq_len(n_points - 1), each = n_others)
  a <- cbind(tab_points[-n_points, , drop = FALSE], tab_points[-1, , drop = FALSE])[tab_index, , drop = FALSE]
  b <- others[rep(seq_len(n_others), n_points - 1), , drop = FALSE]
  if (any(segments_meet(a[, 1], a[, 2], a[, 3], a[, 4], b[, 1], b[, 2], b[, 3], b[, 4]))) {
    return(FALSE)
  }

  # Nothing may lie between the tab and the segment it replaces
  first <- tab_points[1, ]
  last <- tab_points[n_points, ]
  other_ends <- unique(rbind(others[, 1:2, drop = FALSE], others[, 3:4, drop = FALSE]))
  is_shared <- (other_ends[, 1] == first[1] & other_ends[, 2] == first[2]) |
    (other_ends[, 1] == last[1] & other_ends[, 2] == last[2])
  for (row in which(!is_shared)) {
    if (is_inside_line(other_ends[row, ], tab_points)) return(FALSE)
  }

  # The tab keeps its distance everywhere, but less so close to its ends,
  # where it meets other cuts
  required <- function(points) {
    from_ends <- pmin(sqrt((points[, 1] - first[1])^2 + (points[, 2] - first[2])^2),
                      sqrt((points[, 1] - last[1])^2 + (points[, 2] - last[2])^2))
    pmin(clearance, 0.1 * from_ends)
  }
  own_index <- rep(seq_len(n_points), each = n_others)
  own <- tab_points[own_index, , drop = FALSE]
  b <- others[rep(seq_len(n_others), n_points), , drop = FALSE]
  if (any(distance_to_segment(own[, 1], own[, 2], b[, 1], b[, 2], b[, 3], b[, 4]) < required(own))) {
    return(FALSE)
  }
  n_ends <- nrow(other_ends)
  ends <- other_ends[rep(seq_len(n_ends), n_points - 1), , drop = FALSE]
  a <- cbind(tab_points[-n_points, , drop = FALSE], tab_points[-1, , drop = FALSE])
  a <- a[rep(seq_len(n_points - 1), each = n_ends), , drop = FALSE]
  all(distance_to_segment(ends[, 1], ends[, 2], a[, 1], a[, 2], a[, 3], a[, 4]) >= required(ends))
}

#' Give each cut between two pieces a tab where one fits
#'
#' The tab goes on the longest straight part of the cut. Where it would come
#' too close to another cut or to itself, the other side, another part and a smaller tab
#' are tried. A cut on which none of these fits stays without a tab.
#'
#' @param cuts List of cuts with cell_a, cell_b (-1 for the border) and points
#'   in mm
#' @param piece_side Side of a square with the mean area of a piece, in mm
#' @param seed,tabsize,jitter,min_tab_size,max_tab_size See
#'   generate_snic_pieces_internal()
#' @return The cuts, each with forward and reverse, its SVG path in both
#'   directions without the starting point, and tab_segment, the number of the
#'   segment with the tab or NA
#' @noRd
add_snic_tabs <- function(cuts, piece_side, seed, tabsize, jitter,
                          min_tab_size = NULL, max_tab_size = NULL) {
  lines <- lapply(cuts, `[[`, "points")
  segments <- as.matrix(lines_to_segments(lines))
  dimnames(segments) <- NULL
  clearance <- snic_tab_clearance * piece_side
  n_earlier_cuts <- new.env(parent = emptyenv())

  for (index in seq_along(cuts)) {
    cut <- cuts[[index]]
    points <- cut$points
    n_segments <- nrow(points) - 1
    forward <- sprintf("L %.4f %.4f", points[-1, 1], points[-1, 2])
    reverse <- sprintf("L %.4f %.4f", points[-(n_segments + 1), 1], points[-(n_segments + 1), 2])
    cut$tab_segment <- NA_integer_

    if (cut$cell_b >= 0 && tabsize > 0) {
      # Two pieces can share more than one cut; each gets a shape of its own
      pair <- paste(cut$cell_a, cut$cell_b)
      n_before <- n_earlier_cuts[[pair]] %||% 0
      n_earlier_cuts[[pair]] <- n_before + 1
      edge_id <- min(cut$cell_a, cut$cell_b) * 10000 + max(cut$cell_a, cut$cell_b) + n_before * 1e6

      lengths <- sqrt(rowSums((points[-1, , drop = FALSE] - points[-(n_segments + 1), , drop = FALSE])^2))
      longest <- order(-lengths)[seq_len(min(3, n_segments))]
      longest <- longest[lengths[longest] >= 0.2 * piece_side]
      attempts <- expand.grid(side = c(1, -1), segment = longest, size = c(1, 0.75, 0.5))
      own_rows <- which(segments[, 5] == index)
      for (attempt in seq_len(nrow(attempts))) {
        k <- attempts$segment[attempt]
        tab <- generate_tessellation_edge(
          points[k, ], points[k + 1, ], seed, edge_id,
          tabsize = tabsize * attempts$size[attempt], jitter = jitter,
          tab_direction = attempts$side[attempt],
          min_tab_size = min_tab_size, max_tab_size = max_tab_size
        )
        if (!startsWith(tab$forward, "C")) next
        tab_points <- flatten_curves(points[k, ], tab$forward)
        # The path has rounded numbers; the ends are the cut's own points
        tab_points[nrow(tab_points), ] <- points[k + 1, ]
        if (!tab_meets_itself(tab_points, clearance / 3) &&
              tab_is_clear(tab_points, segments[-own_rows[k], 1:4, drop = FALSE], clearance)) {
          forward[k] <- tab$forward
          reverse[k] <- tab$reverse
          cut$tab_segment <- k
          n_steps <- nrow(tab_points) - 1
          segments <- rbind(
            segments[-own_rows[k], , drop = FALSE],
            cbind(tab_points[-(n_steps + 1), ], tab_points[-1, ], 0, 0)
          )
          break
        }
      }
    }
    cut$forward <- paste(forward, collapse = " ")
    cut$reverse <- paste(rev(reverse), collapse = " ")
    cuts[[index]] <- cut
  }
  cuts
}

# ============================================================================
# Pieces
# ============================================================================

#' Build pieces from the label matrix of a segmentation
#'
#' @param labels Integer matrix (H x W) of superpixel labels
#' @param size Canvas dimensions c(height, width) in mm
#' @param seed,tabsize,jitter,min_tab_size,max_tab_size,cut_style,merge_small
#'   See generate_snic_pieces_internal()
#' @return List with
#'   - pieces: list of pieces, in the order of their labels
#'   - adjacency: data frame with a row per border cut and per pair of
#'     neighbours, with the ends of the longest cut between them
#'   - edge_map: the SVG paths of all cuts
#'
#' @keywords internal
build_snic_pieces <- function(labels, size, seed, tabsize = 6, jitter = 2,
                              min_tab_size = NULL, max_tab_size = NULL,
                              cut_style = "medium", merge_small = TRUE) {
  n_superpixels <- length(unique(as.vector(labels)))
  labels <- clean_snic_regions(labels, merge_small)
  region_labels <- sort(unique(as.vector(labels)))
  n_pieces <- length(region_labels)
  if (n_pieces < n_superpixels / 2) {
    cli::cli_warn(c(
      "Merging left {n_pieces} piece{?s} of {n_superpixels} superpixels.",
      "i" = "{.code merge_small = FALSE} keeps small and enclosed superpixels; a higher {.arg compactness} gives more even ones."
    ))
  }
  regions <- matrix(match(labels, region_labels), nrow(labels))
  scale <- c(size[2] / ncol(labels), size[1] / nrow(labels))
  piece_side <- sqrt(size[1] * size[2] / length(region_labels))

  traced <- trace_snic_cuts(regions)
  lines <- simplify_snic_cuts(traced, scale, snic_cut_tolerances[[cut_style]] * piece_side)
  cuts <- Map(function(cut, points) {
    on_border <- cut$label_b < 0
    list(
      cell_a = cut$label_a, cell_b = if (on_border) -1L else cut$label_b, points = points,
      n_sides = nrow(cut$points) - 1L
    )
  }, traced$cuts, lines)
  cuts <- add_snic_tabs(cuts, piece_side, seed, tabsize, jitter, min_tab_size, max_tab_size)
  between_pieces <- vapply(cuts, function(cut) cut$cell_b >= 0, logical(1))
  n_cuts <- sum(between_pieces)
  n_tabs <- sum(vapply(cuts[between_pieces], function(cut) !is.na(cut$tab_segment), logical(1)))
  if (tabsize > 0 && n_tabs < n_cuts / 2) {
    cli::cli_warn(c(
      "Only {n_tabs} of {n_cuts} cuts between pieces have a tab; the others leave no room for one.",
      "i" = "Smaller tabs or less {.arg jitter} may fit."
    ))
  }

  outline_regions <- vapply(traced$outlines, `[[`, numeric(1), "label")
  pixels <- split(seq_along(regions), regions)
  pieces <- lapply(seq_along(region_labels), function(region) {
    columns <- (pixels[[region]] - 1) %/% nrow(regions)
    rows <- (pixels[[region]] - 1) %% nrow(regions)
    pixel_centers <- cbind((columns + 0.5) * scale[1], (rows + 0.5) * scale[2])
    build_snic_piece(region, region_labels[region], traced$outlines[outline_regions == region],
                     cuts, lines, pixel_centers)
  })

  cell_a <- vapply(cuts, `[[`, numeric(1), "cell_a")
  cell_b <- vapply(cuts, `[[`, numeric(1), "cell_b")
  n_sides <- vapply(cuts, `[[`, numeric(1), "n_sides")
  first_points <- t(vapply(cuts, function(cut) cut$points[1, ], numeric(2)))
  last_points <- t(vapply(cuts, function(cut) cut$points[nrow(cut$points), ], numeric(2)))
  adjacency <- data.frame(
    cell_a = as.integer(cell_a), cell_b = as.integer(cell_b),
    v1_x = first_points[, 1], v1_y = first_points[, 2],
    v2_x = last_points[, 1], v2_y = last_points[, 2]
  )[order(cell_a, cell_b, -n_sides), ]
  repeated <- adjacency$cell_b >= 0 & duplicated(adjacency[, c("cell_a", "cell_b")])
  adjacency <- adjacency[!repeated, ]
  rownames(adjacency) <- NULL

  edge_names <- ifelse(cell_b < 0, sprintf("E%d-boundary", cell_a), sprintf("E%d-%d", cell_a, cell_b))
  edge_map <- lapply(cuts, function(cut) {
    list(
      forward = cut$forward, reverse = cut$reverse,
      start = cut$points[1, ], end = cut$points[nrow(cut$points), ],
      cell_a = cut$cell_a, cell_b = cut$cell_b
    )
  })
  names(edge_map) <- make.unique(edge_names, sep = "-")

  list(pieces = pieces, adjacency = adjacency, edge_map = edge_map)
}

#' Build one piece from its outlines
#'
#' @param region Number of the piece
#' @param label Label of its superpixel
#' @param outlines Its outlines from trace_snic_cuts()
#' @param cuts Cuts from add_snic_tabs()
#' @param lines List with the points of each cut
#' @param pixel_centers Matrix with the centres of its pixels in mm
#' @return A piece object
#' @noRd
build_snic_piece <- function(region, label, outlines, cuts, lines, pixel_centers) {
  polygons <- lapply(outlines, outline_points, lines = lines)
  # The outer outline first, then the holes
  outer_first <- order(-vapply(polygons, signed_area, numeric(1)))
  outlines <- outlines[outer_first]
  polygons <- polygons[outer_first]

  edge_segments <- list()
  n_vertices <- 0
  paths <- vapply(outlines, function(outline) {
    starts <- t(vapply(seq_along(outline$cuts), function(k) {
      points <- lines[[outline$cuts[k]]]
      points[if (outline$forward[k]) 1 else nrow(points), ]
    }, numeric(2)))
    # Start at the junction that comes first by its angle around their mean
    first <- which.min(atan2(starts[, 2] - mean(starts[, 2]), starts[, 1] - mean(starts[, 1])))
    walk <- c(first:nrow(starts), seq_len(first - 1))
    steps <- vapply(walk, function(k) {
      cut <- cuts[[outline$cuts[k]]]
      n_vertices <<- n_vertices + 1
      path <- if (outline$forward[k]) cut$forward else cut$reverse
      neighbor <- if (cut$cell_b < 0) -1L else if (cut$cell_a == region) cut$cell_b else cut$cell_a
      key <- if (neighbor < 0) sprintf("boundary_%d", n_vertices) else as.character(neighbor)
      segment_path <- sprintf("M %.4f %.4f %s", starts[k, 1], starts[k, 2], path)
      if (!is.null(edge_segments[[key]])) {
        segment_path <- paste(edge_segments[[key]]$path, segment_path)
      }
      edge_segments[[key]] <<- list(path = segment_path, neighbor_id = neighbor, is_boundary = neighbor < 0)
      path
    }, character(1))
    sprintf("M %.4f %.4f %s Z", starts[first, 1], starts[first, 2], paste(steps, collapse = " "))
  }, character(1))
  path <- paste(paths, collapse = " ")

  center <- find_piece_center(pixel_centers, polygons)
  list(
    id = region,
    path = path,
    parsed_segments = tryCatch(parse_svg_path(path), error = function(e) NULL),
    edge_segments = edge_segments,
    center = center,
    type = "snic",
    is_boundary = any(vapply(edge_segments, `[[`, logical(1), "is_boundary")),
    fusion_group = NA,
    fused_edges = list(),
    fused_neighbor_ids = list(),
    snic_pos = list(centroid_x = center[1], centroid_y = center[2], n_vertices = n_vertices, label = label)
  )
}

#' Find the centre of a piece
#'
#' The centroid of its pixels, or, where that lies outside the piece, the pixel
#' farthest from its outline.
#'
#' @inheritParams build_snic_piece
#' @param polygons The piece's outlines in mm, the outer one first
#' @return c(x, y) in mm
#' @noRd
find_piece_center <- function(pixel_centers, polygons) {
  is_in_piece <- function(point) {
    is_inside_line(point, polygons[[1]]) &&
      !any(vapply(polygons[-1], is_inside_line, logical(1), point = point))
  }
  centroid <- colMeans(pixel_centers)
  if (is_in_piece(centroid)) return(centroid)

  candidates <- pixel_centers[unique(round(seq(1, nrow(pixel_centers), length.out = 500))), , drop = FALSE]
  candidates <- candidates[apply(candidates, 1, is_in_piece), , drop = FALSE]
  if (nrow(candidates) == 0) return(centroid)
  sides <- do.call(rbind, lapply(polygons, function(points) {
    cbind(points, points[c(seq_len(nrow(points))[-1], 1L), , drop = FALSE])
  }))
  distances <- apply(candidates, 1, function(point) {
    min(distance_to_segment(point[1], point[2], sides[, 1], sides[, 2], sides[, 3], sides[, 4]))
  })
  candidates[which.max(distances), ]
}
