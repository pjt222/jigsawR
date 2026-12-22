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

#' Render the shared image definition for image-filled pieces
#'
#' The image is stored once and each piece refers to it by its id. The id is
#' derived from the image and its size, so that a puzzle never refers to a
#' different image of another puzzle in the same HTML page.
#'
#' @param image_data_uri Base64 data URI of the source image
#' @param width,height Size at which the image is drawn, in mm
#' @return List with id and defs, the SVG <defs> element
#'
#' @keywords internal
render_image_def <- function(image_data_uri, width, height) {
  size_attrs <- sprintf('width="%.1f" height="%.1f"', width, height)
  image_id <- paste0("puzzle-image-", rlang::hash(paste(size_attrs, image_data_uri)))
  list(
    id = image_id,
    defs = sprintf(
      '<defs>\n  <image id="%s" href="%s" %s preserveAspectRatio="none" />\n</defs>',
      image_id, image_data_uri, size_attrs
    )
  )
}

#' Render image-filled puzzle pieces
#'
#' Generates SVG elements where each piece shows its region of the source image,
#' with optional stroke outlines.
#'
#' @param pieces List of piece objects
#' @param image_id Id of the shared image, from render_image_def()
#' @param stroke_width Stroke width for piece outlines
#' @param colors Vector of stroke colors per piece
#' @param opacity Piece opacity (0.0 to 1.0)
#' @return Character vector of SVG group elements
#'
#' @keywords internal
render_image_filled_pieces <- function(pieces, image_id,
                                        stroke_width = 1.5, colors = "black",
                                        opacity = 1.0) {
  if (length(colors) == 1) {
    colors <- rep(colors, length(pieces))
  }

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
      '    <use href="#%s" x="%.4f" y="%.4f" />\n',
      '  </g>\n',
      '  <path d="%s" fill="none" stroke="%s" stroke-width="%.1f" />\n',
      '</g>'),
      opacity_attr,
      piece_id, piece$path,
      piece_id,
      image_id, img_x, img_y,
      piece$path, color, stroke_width
    )
  })
}
