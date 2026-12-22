# Image Fill Rendering for SVG
#
# Provides SVG rendering support for image-filled puzzle pieces.
# Used by SNIC puzzles where each piece shows its region of the source image.
#
# Implements Issue #80: Image fill support for SNIC puzzle type

# ============================================================================
# Image Encoding
# ============================================================================

#' Encode image as base64 data URI
#'
#' Loads an image and encodes it as a base64 data URI string suitable
#' for embedding in SVG. Only the first frame of a multi-frame image is used.
#' The image's metadata is left out when it is larger than 1 MiB.
#'
#' @param image_path Path to the image file
#' @param max_image_pixels NULL for no limit, or the largest number of pixels
#'   to embed; larger images are reduced to it (see
#'   \code{\link{generate_puzzle}})
#' @return Base64 data URI string (e.g., "data:image/jpeg;base64,...")
#'
#' @keywords internal
encode_image_base64 <- function(image_path, max_image_pixels = NULL) {
  if (!has_magick()) {
    cli::cli_abort(c(
      "Package {.pkg magick} is required for image fill rendering.",
      "i" = "Install with: {.code install.packages('magick')}"
    ))
  }

  if (!file.exists(image_path)) {
    cli::cli_abort("Image file not found: {.file {image_path}}")
  }

  img <- read_snic_image(image_path, max_image_pixels)

  encoded <- base64enc::base64encode(write_jpeg_bytes(img))

  paste0("data:image/jpeg;base64,", encoded)
}

#' Write an image as JPEG, without its metadata if that is large
#'
#' @param img A magick image
#' @param max_metadata_bytes Largest size of the metadata to keep, in bytes
#' @return Raw vector with the JPEG file
#'
#' @keywords internal
write_jpeg_bytes <- function(img, max_metadata_bytes = 1048576) {
  with_metadata <- magick::image_write(img, format = "jpeg", quality = 90)
  if (length(with_metadata) <= max_metadata_bytes) return(with_metadata)

  without_metadata <- magick::image_write(magick::image_strip(img), format = "jpeg", quality = 90)
  if (length(with_metadata) - length(without_metadata) > max_metadata_bytes) {
    without_metadata
  } else {
    with_metadata
  }
}

# ============================================================================
# SVG Clip Path Generation
# ============================================================================

#' Render SVG clip path definitions for pieces
#'
#' Generates SVG <defs> with <clipPath> elements for each piece,
#' allowing image regions to be clipped to piece shapes.
#'
#' @param pieces List of piece objects with path data
#' @return SVG string containing <defs> with clip paths
#'
#' @keywords internal
render_image_clip_defs <- function(pieces) {
  clip_paths <- sapply(seq_along(pieces), function(i) {
    piece <- pieces[[i]]
    piece_id <- piece$id %||% i
    sprintf('  <clipPath id="piece-%d-clip"><path d="%s" /></clipPath>',
            piece_id, piece$path)
  })

  paste0("<defs>\n", paste(clip_paths, collapse = "\n"), "\n</defs>")
}

# ============================================================================
# Image-Filled Piece Rendering
# ============================================================================

#' Render image-filled puzzle pieces
#'
#' Generates SVG elements where each piece shows its region of the source image,
#' with optional stroke outlines.
#'
#' @param pieces List of piece objects
#' @param image_data_uri Base64 data URI of the source image
#' @param canvas_size Canvas dimensions c(width, height)
#' @param canvas_offset ViewBox offset c(x, y)
#' @param stroke_width Stroke width for piece outlines
#' @param colors Vector of stroke colors per piece
#' @param opacity Piece opacity (0.0 to 1.0)
#' @param image_width Original image width in pixels
#' @param image_height Original image height in pixels
#' @param original_canvas_size Original canvas size before offset expansion,
#'   used to size the clipped image correctly. If NULL, uses canvas_size.
#' @return Character vector of SVG group elements
#'
#' @keywords internal
render_image_filled_pieces <- function(pieces, image_data_uri, canvas_size,
                                        canvas_offset = c(0, 0),
                                        stroke_width = 1.5, colors = "black",
                                        opacity = 1.0,
                                        image_width = NULL, image_height = NULL,
                                        original_canvas_size = NULL) {
  if (length(colors) == 1) {
    colors <- rep(colors, length(pieces))
  }

  # Use original (pre-offset-expansion) canvas for image dimensions
  orig <- original_canvas_size %||% canvas_size
  img_w <- orig[1]  # width
  img_h <- orig[2]  # height

  sapply(seq_along(pieces), function(i) {
    piece <- pieces[[i]]
    piece_id <- piece$id %||% i
    color <- colors[min(i, length(colors))]

    opacity_attr <- if (opacity < 1.0) sprintf(' opacity="%.2f"', opacity) else ""

    # Per-piece image offset (tracks radial/repel translation)
    img_x <- piece$offset_dx %||% 0
    img_y <- piece$offset_dy %||% 0

    # Clipped image group + stroke outline
    sprintf(paste0(
      '<g%s>\n',
      '  <clipPath id="piece-%d-clip"><path d="%s" /></clipPath>\n',
      '  <g clip-path="url(#piece-%d-clip)">\n',
      '    <image href="%s" x="%.4f" y="%.4f" width="%.1f" height="%.1f" preserveAspectRatio="none" />\n',
      '  </g>\n',
      '  <path d="%s" fill="none" stroke="%s" stroke-width="%.1f" />\n',
      '</g>'),
      opacity_attr,
      piece_id, piece$path,
      piece_id,
      image_data_uri, img_x, img_y, img_w, img_h,
      piece$path, color, stroke_width
    )
  })
}
