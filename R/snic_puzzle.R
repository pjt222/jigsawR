# SNIC Superpixel Puzzle Implementation
#
# Generates puzzle pieces using SNIC (Simple Non-Iterative Clustering)
# superpixel segmentation. Unlike geometric puzzle types, SNIC creates
# image-aware pieces where boundaries follow natural features in a photograph.
#
# Implements Issue #80: SNIC superpixel puzzle type

# ============================================================================
# Dependency Check
# ============================================================================

#' Check if snic package is available
#'
#' @return TRUE if snic is installed, FALSE otherwise
#' @keywords internal
has_snic <- function() {
  requireNamespace("snic", quietly = TRUE)
}

#' Check if magick package is available
#'
#' @return TRUE if magick is installed, FALSE otherwise
#' @keywords internal
has_magick <- function() {

  requireNamespace("magick", quietly = TRUE)
}

# ============================================================================
# Image Loading
# ============================================================================

#' Check a max_image_pixels argument
#'
#' @param max_image_pixels NULL, or a single number of at least 1
#' @param call The call the error names, by default the caller's
#' @return NULL, invisibly; aborts on an invalid value
#' @noRd
check_max_image_pixels <- function(max_image_pixels, call = parent.frame()) {
  if (is.null(max_image_pixels)) {
    return(invisible(NULL))
  }
  if (!is.numeric(max_image_pixels) || length(max_image_pixels) != 1 ||
      is.na(max_image_pixels) || !is.finite(max_image_pixels) ||
      max_image_pixels < 1) {
    cli::cli_abort(
      "{.arg max_image_pixels} must be NULL or a single number of at least 1.",
      call = call
    )
  }
  invisible(NULL)
}

#' Whether magick reads a file at this path after a format prefix
#'
#' magick passes a file name that follows a prefix such as "png:" through
#' normalizePath(), which on Windows turns a network path into a wrong local
#' path. A path on a drive letter, or any path on another system, is read as
#' given.
#'
#' @param temp_path Path of the file
#' @param os_type Operating system type, as in .Platform$OS.type
#' @return TRUE or FALSE
#' @noRd
temp_path_is_readable_by_magick <- function(temp_path, os_type = .Platform$OS.type) {
  os_type != "windows" || grepl("^[A-Za-z]:", temp_path)
}

#' Parse an image's format and pixel size from its leading bytes
#'
#' Reads the header of a PNG, JPEG, GIF or BMP file without decoding the
#' image. For a GIF, the size covers the logical screen and the first frame,
#' whichever is larger along each axis.
#'
#' @param file_bytes The file's bytes, as a raw vector
#' @return List with format ("png", "jpeg", "gif" or "bmp"), width and
#'   height, for a JPEG scaled_decode, TRUE when libjpeg can decode it at a
#'   reduced scale without keeping the whole image, and for a GIF screen
#'   (width, height) and frame (left, top, width, height) of the first frame;
#'   or NULL when the bytes are not one of these formats or the header
#'   cannot be read
#' @noRd
parse_image_header <- function(file_bytes) {
  n_bytes <- length(file_bytes)
  read_uint <- function(offset, size, endian) {
    if (offset + size - 1 > n_bytes) return(NA_real_)
    value_bytes <- file_bytes[offset:(offset + size - 1)]
    if (endian == "big") value_bytes <- rev(value_bytes)
    sum(as.numeric(value_bytes) * 256^(seq_len(size) - 1))
  }
  has_prefix <- function(prefix) {
    n_bytes >= length(prefix) && identical(file_bytes[seq_along(prefix)], prefix)
  }
  header_of <- function(format, width, height) {
    if (is.na(width) || is.na(height) || width < 1 || height < 1) return(NULL)
    list(format = format, width = width, height = height)
  }
  # Real files have a few dozen JPEG segments before the first scan and a few
  # hundred GIF sub-blocks before the first frame. A file with more is not
  # read, so that crafted bytes cannot keep the walk below busy for seconds.
  max_jpeg_segments <- 10000
  max_gif_sub_blocks <- 100000
  # Position of the first byte after `position` that is not FF, or NA. The
  # window doubles, so a run of fill bytes costs time in proportion to its
  # length.
  next_non_fill <- function(position) {
    window_size <- 64
    repeat {
      window_start <- position + 1
      if (window_start > n_bytes) return(NA_real_)
      window_end <- min(n_bytes, position + window_size)
      offset <- match(FALSE, file_bytes[window_start:window_end] == as.raw(0xFF))
      if (!is.na(offset)) return(window_start + offset - 1)
      position <- window_end
      window_size <- window_size * 2
    }
  }

  # PNG: signature, then the IHDR chunk with width and height
  if (has_prefix(as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A)))) {
    if (n_bytes < 24 || !identical(file_bytes[13:16], charToRaw("IHDR"))) return(NULL)
    return(header_of("png", read_uint(17, 4, "big"), read_uint(21, 4, "big")))
  }

  # GIF: logical screen, then extensions up to the first image descriptor
  if (has_prefix(charToRaw("GIF87a")) || has_prefix(charToRaw("GIF89a"))) {
    screen_width <- read_uint(7, 2, "little")
    screen_height <- read_uint(9, 2, "little")
    if (n_bytes < 13) return(NULL)
    packed_fields <- as.integer(file_bytes[11])
    # First sub-block size of each accepted extension label, as GIF89a fixes
    # it; NA for a comment, whose first sub-block may have any non-zero size
    first_block_sizes <- c("249" = 4, "1" = 12, "255" = 11, "254" = NA)
    position <- 14
    if (bitwAnd(packed_fields, 0x80) != 0) {
      position <- position + 3 * 2^(bitwAnd(packed_fields, 0x07) + 1)
    }
    sub_blocks_walked <- 0
    while (position <= n_bytes) {
      block_type <- file_bytes[position]
      if (block_type == as.raw(0x2C)) {
        frame_left <- read_uint(position + 1, 2, "little")
        frame_top <- read_uint(position + 3, 2, "little")
        frame_width <- read_uint(position + 5, 2, "little")
        frame_height <- read_uint(position + 7, 2, "little")
        gif_header <- header_of(
          "gif",
          max(screen_width, frame_left + frame_width),
          max(screen_height, frame_top + frame_height)
        )
        if (is.null(gif_header)) return(NULL)
        gif_header$screen <- c(width = screen_width, height = screen_height)
        gif_header$frame <- c(left = frame_left, top = frame_top,
                              width = frame_width, height = frame_height)
        return(gif_header)
      }
      if (block_type != as.raw(0x21)) return(NULL)
      # Extension: introducer, label, then data sub-blocks up to a zero size.
      # ImageMagick reads on past an application extension whose first
      # sub-block is empty, so only the labels above are accepted, each with
      # a first sub-block of the size GIF89a gives it
      if (position + 2 > n_bytes) return(NULL)
      label_key <- as.character(as.integer(file_bytes[position + 1]))
      first_block_size <- as.integer(file_bytes[position + 2])
      if (!(label_key %in% names(first_block_sizes)) || first_block_size == 0) return(NULL)
      required_size <- first_block_sizes[[label_key]]
      if (!is.na(required_size) && first_block_size != required_size) return(NULL)
      position <- position + 2
      repeat {
        # Every extension has at least two sub-blocks, so this bounds the walk
        sub_blocks_walked <- sub_blocks_walked + 1
        if (position > n_bytes || sub_blocks_walked > max_gif_sub_blocks) return(NULL)
        sub_block_size <- as.integer(file_bytes[position])
        position <- position + 1 + sub_block_size
        if (sub_block_size == 0) break
      }
    }
    return(NULL)
  }

  # BMP: file header, then a DIB header whose size tells its layout
  if (has_prefix(charToRaw("BM"))) {
    dib_size <- read_uint(15, 4, "little")
    if (is.na(dib_size)) return(NULL)
    if (dib_size == 12) {
      return(header_of("bmp", read_uint(19, 2, "little"), read_uint(21, 2, "little")))
    }
    # Only the Windows info headers, with uncompressed, run-length or
    # bit-field pixel data: ImageMagick decodes an embedded JPEG or PNG
    # (compression 4 or 5) at its own size, not at the header's
    if (!(dib_size %in% c(40, 52, 56, 108, 124))) return(NULL)
    compression <- read_uint(31, 4, "little")
    if (is.na(compression) || !(compression %in% 0:3)) return(NULL)
    bmp_width <- read_uint(19, 4, "little")
    bmp_height <- read_uint(23, 4, "little")
    # Width and height are signed; a negative height means top-down rows
    if (!is.na(bmp_width) && bmp_width >= 2^31) bmp_width <- bmp_width - 2^32
    if (!is.na(bmp_height) && bmp_height >= 2^31) bmp_height <- abs(bmp_height - 2^32)
    return(header_of("bmp", bmp_width, bmp_height))
  }

  # JPEG: walk the marker segments up to the first scan (SOS). The frame
  # header (SOFn) gives the size, and the first scan tells whether libjpeg can
  # decode the image at a reduced scale. libjpeg skips FF 00 and other bytes
  # between segments, so a walk that read them could miss a frame header
  # libjpeg sees. Only the markers libjpeg reads as segments with a length are
  # accepted; anything else makes the header unreadable.
  if (has_prefix(as.raw(c(0xFF, 0xD8)))) {
    frame_markers <- c(0xC0:0xC3, 0xC5:0xC7, 0xC9:0xCB, 0xCD:0xCF)
    segment_markers <- c(0xC4, 0xCC, 0xDB, 0xDD, 0xE0:0xEF, 0xFE)
    jpeg_frame <- NULL
    segments_walked <- 0
    position <- 3
    while (position < n_bytes) {
      if (file_bytes[position] != as.raw(0xFF)) return(NULL)
      marker <- as.integer(file_bytes[position + 1])
      if (marker == 0xFF) {
        # Fill bytes before a marker: move to the last FF of the run
        next_marker <- next_non_fill(position)
        if (is.na(next_marker)) return(NULL)
        position <- next_marker - 1
        next
      }
      segments_walked <- segments_walked + 1
      if (segments_walked > max_jpeg_segments) return(NULL)
      if (marker == 0xDA) {
        if (is.null(jpeg_frame) || position + 4 > n_bytes) return(NULL)
        scan_components <- as.integer(file_bytes[position + 4])
        # libjpeg decodes a baseline 8-bit frame whose first scan holds every
        # component without keeping the whole image, so it can decode it at a
        # reduced scale. Progressive frames and frames with one scan per
        # component keep a full-size coefficient buffer; they, and the frame
        # types not measured, are treated like the other formats.
        return(list(
          format = "jpeg", width = jpeg_frame$width, height = jpeg_frame$height,
          scaled_decode = jpeg_frame$baseline && scan_components == jpeg_frame$components
        ))
      }
      if (!(marker %in% c(frame_markers, segment_markers))) return(NULL)
      segment_length <- read_uint(position + 2, 2, "big")
      if (is.na(segment_length) || segment_length < 2) return(NULL)
      if (marker %in% frame_markers) {
        # libjpeg refuses a second frame header and a length that does not
        # match the number of components
        if (!is.null(jpeg_frame) || position + 9 > n_bytes) return(NULL)
        frame_components <- as.integer(file_bytes[position + 9])
        if (segment_length != 8 + 3 * frame_components) return(NULL)
        frame_size <- header_of(
          "jpeg",
          read_uint(position + 7, 2, "big"),
          read_uint(position + 5, 2, "big")
        )
        if (is.null(frame_size)) return(NULL)
        jpeg_frame <- list(
          width = frame_size$width, height = frame_size$height,
          components = frame_components,
          baseline = marker == 0xC0 && as.integer(file_bytes[position + 4]) == 8
        )
      }
      position <- position + 2 + segment_length
    }
    return(NULL)
  }

  NULL
}

#' Fit an image size into a pixel budget
#'
#' @param width,height Image size in pixels
#' @param max_pixels Largest number of pixels allowed
#' @return List with width and height: the size scaled down to at most
#'   max_pixels pixels, keeping the aspect ratio up to rounding, or the size
#'   itself when it already fits
#' @noRd
fit_pixel_budget <- function(width, height, max_pixels) {
  if (width * height <= max_pixels) {
    return(list(width = width, height = height))
  }
  scale_factor <- sqrt(max_pixels / (width * height))
  fitted_width <- max(1, floor(width * scale_factor))
  fitted_height <- max(1, floor(height * scale_factor))
  while (fitted_width * fitted_height > max_pixels) {
    if (fitted_width >= fitted_height) {
      fitted_width <- fitted_width - 1
    } else {
      fitted_height <- fitted_height - 1
    }
  }
  list(width = fitted_width, height = fitted_height)
}

#' Whether ImageMagick reads a "Raw profile type" text within the text
#'
#' ImageMagick's PNG reader turns a text chunk whose keyword starts with
#' "Raw profile type " into a profile of the length the text states, filled
#' from the hexadecimal digits that follow. This follows that reader
#' (ImageMagick 6.9) and accepts a text only when the length is found where
#' the reader looks for it and the text holds the digits for it, so that the
#' profile is never larger than the text.
#'
#' @param text_bytes The text as libpng passes it on: the bytes before its
#'   first NUL
#' @return TRUE or FALSE
#' @noRd
raw_profile_is_readable <- function(text_bytes) {
  # A decompressed text can be tens of megabytes: grepRaw() and slices of a
  # mebibyte keep the memory used here small next to the text itself
  n_bytes <- length(text_bytes)
  # The reader skips the first byte and the rest of the profile type line,
  newline_at <- grepRaw(as.raw(0x0A), text_bytes, offset = 2, fixed = TRUE)
  if (length(newline_at) == 0) return(FALSE)
  # then spaces and newlines up to the length
  length_at <- grepRaw("[^ \n]", text_bytes, offset = newline_at)
  if (length(length_at) == 0) return(FALSE)
  # The length must be 1 to 10 digits, followed by a space or a newline in the text
  length_field <- text_bytes[length_at:min(n_bytes, length_at + 10)]
  digit_count <- match(FALSE, length_field >= as.raw(0x30) & length_field <= as.raw(0x39)) - 1
  if (is.na(digit_count) || digit_count < 1) return(FALSE)
  delimiter <- length_field[digit_count + 1]
  if (delimiter != as.raw(0x20) && delimiter != as.raw(0x0A)) return(FALSE)
  declared_length <- as.numeric(rawToChar(length_field[seq_len(digit_count)]))
  if (declared_length < 1 || declared_length > 2147483647) return(FALSE)
  # The text must hold two hexadecimal digits for each declared byte
  hex_digit_bins <- c(0x30:0x39, 0x61:0x66) + 1
  needed_digits <- 2 * declared_length
  hex_digit_count <- 0
  slice_start <- length_at + digit_count
  while (slice_start <= n_bytes && hex_digit_count < needed_digits) {
    slice_end <- min(n_bytes, slice_start + 1048575)
    byte_counts <- tabulate(as.integer(text_bytes[slice_start:slice_end]) + 1L, nbins = 256)
    hex_digit_count <- hex_digit_count + sum(byte_counts[hex_digit_bins])
    slice_start <- slice_end + 1
  }
  hex_digit_count >= needed_digits
}

#' Check one PNG text or colour profile chunk before ImageMagick reads it
#'
#' @param chunk_name "tEXt", "zTXt", "iTXt" or "iCCP"
#' @param chunk_data The chunk's data, as a raw vector
#' @param budget_left Compressed bytes that may still be checked and kept
#' @return A list: `keep`, whether to keep the chunk, and `used`, the
#'   compressed bytes the chunk uses up, kept or not; 0 for a chunk that is
#'   not compressed or not checked against the budget
#' @noRd
check_png_metadata_chunk <- function(chunk_name, chunk_data, budget_left) {
  n_bytes <- length(chunk_data)
  verdict <- function(keep, used = 0) list(keep = keep, used = used)
  from <- function(start) if (start <= n_bytes) chunk_data[start:n_bytes] else raw(0)
  before_nul <- function(bytes) {
    nul_at <- grepRaw(as.raw(0), bytes, fixed = TRUE)
    if (length(nul_at) == 0) bytes else bytes[seq_len(nul_at - 1)]
  }
  inflate <- function(compressed) tryCatch(memDecompress(compressed, "gzip"), error = function(e) NULL)
  # Each of these chunks starts with a keyword of 1 to 79 bytes and a NUL
  keyword_length <- match(as.raw(0), chunk_data[seq_len(min(n_bytes, 80))]) - 1
  if (is.na(keyword_length) || keyword_length < 1) return(verdict(FALSE))
  raw_profile <- keyword_length >= 17 && identical(chunk_data[1:17], charToRaw("Raw profile type "))
  text_is_readable <- function(text_bytes) !raw_profile || raw_profile_is_readable(before_nul(text_bytes))

  if (chunk_name == "tEXt") return(verdict(text_is_readable(from(keyword_length + 2))))
  if (chunk_name == "iTXt") {
    # Compression flag and method, then a language tag and a translated
    # keyword, each ended by a NUL, then the text
    if (n_bytes < keyword_length + 5) return(verdict(FALSE))
    compressed <- chunk_data[keyword_length + 2] == as.raw(1)
    if (!compressed && chunk_data[keyword_length + 2] != as.raw(0)) return(verdict(FALSE))
    if (compressed && chunk_data[keyword_length + 3] != as.raw(0)) return(verdict(FALSE))
    after_method <- from(keyword_length + 4)
    first_nul <- grepRaw(as.raw(0), after_method, fixed = TRUE)
    if (length(first_nul) == 0) return(verdict(FALSE))
    second_nul <- grepRaw(as.raw(0), after_method, offset = first_nul + 1, fixed = TRUE)
    if (length(second_nul) == 0) return(verdict(FALSE))
    text_bytes <- if (second_nul < length(after_method)) {
      after_method[(second_nul + 1):length(after_method)]
    } else {
      raw(0)
    }
    if (!compressed) return(verdict(text_is_readable(text_bytes)))
    if (n_bytes > budget_left || length(text_bytes) == 0) return(verdict(FALSE))
    # From here on, the chunk uses up its size of the budget, kept or not
    if (!raw_profile) return(verdict(TRUE, n_bytes))
    inflated <- inflate(text_bytes)
    return(verdict(!is.null(inflated) && text_is_readable(inflated), n_bytes))
  }
  # zTXt and iCCP: a compression method of 0, then a zlib stream
  if (n_bytes < keyword_length + 3 || chunk_data[keyword_length + 2] != as.raw(0)) return(verdict(FALSE))
  if (n_bytes > budget_left) return(verdict(FALSE))
  # From here on, the chunk uses up its size of the budget, kept or not
  if (chunk_name == "zTXt" && !raw_profile) return(verdict(TRUE, n_bytes))
  inflated <- inflate(from(keyword_length + 3))
  if (is.null(inflated)) return(verdict(FALSE, n_bytes))
  if (chunk_name == "zTXt") return(verdict(text_is_readable(inflated), n_bytes))
  # The profile must hold the length it declares
  if (length(inflated) < 132) return(verdict(FALSE, n_bytes))
  declared_length <- sum(as.numeric(inflated[1:4]) * c(16777216, 65536, 256, 1))
  verdict(declared_length >= 132 && declared_length <= length(inflated), n_bytes)
}

#' Copy of a PNG's bytes without metadata ImageMagick could expand
#'
#' libpng decompresses zTXt and iCCP chunks, and libpng and ImageMagick size
#' some buffers from lengths these chunks state. ImageMagick 6.9.12 and 6.9.13
#' do not have libpng decompress iTXt chunks; they are checked like zTXt in
#' case another version does. Before ImageMagick reads a PNG under a pixel
#' limit, those chunks are checked here and a chunk that fails is left out:
#' compressed chunks are kept while their data totals at most
#' `compressed_budget` bytes; an iCCP chunk only if its profile, decompressed
#' here, holds the length it declares; a raw profile text only if
#' raw_profile_is_readable() accepts it. A compressed chunk uses up its size
#' of the budget once it is checked, kept or not, so that no more than the
#' budget is decompressed here. Other chunks are copied unchanged,
#' and so are the bytes after IEND, which libpng does not read. Without IEND,
#' the copy ends after the last chunk the file holds entirely, so a chunk cut
#' short by the end of the file is not passed on; ImageMagick fails on such a
#' file with or without that chunk. Real files have a few dozen text
#' chunks and at most a few thousand chunks in all; text and profile chunks
#' after the first `max_checked_chunks` are left out unchecked, and a file
#' with more than `max_chunks` chunks is not read, which bounds the time the
#' walk takes.
#'
#' @param file_bytes The PNG's bytes, as a raw vector
#' @param compressed_budget Largest total size, in bytes, of the compressed
#'   chunks kept. Deflate expands data at most about 1,032 times, so this
#'   also bounds the decompressed metadata.
#' @param max_chunks Largest number of chunks walked
#' @param max_checked_chunks Largest number of text and profile chunks checked
#' @return The bytes to decode, as a raw vector: file_bytes itself when
#'   nothing is left out; or NULL when the file has more than max_chunks chunks
#' @noRd
png_without_unreadable_metadata <- function(file_bytes, compressed_budget = 65536,
                                            max_chunks = 100000, max_checked_chunks = 1000) {
  n_bytes <- length(file_bytes)
  # A chunk's length and type, each read as one number from its first 8 bytes
  big_endian_weights <- c(16777216, 65536, 256, 1)
  field_weights <- cbind(c(big_endian_weights, 0, 0, 0, 0), c(0, 0, 0, 0, big_endian_weights))
  type_code <- function(chunk_name) sum(as.numeric(charToRaw(chunk_name)) * big_endian_weights)
  checked_codes <- vapply(c("tEXt", "zTXt", "iTXt", "iCCP"), type_code, numeric(1))
  end_code <- type_code("IEND")
  dropped_ranges <- list()
  budget_left <- compressed_budget
  chunks_walked <- 0
  chunks_checked <- 0
  reached_end <- FALSE
  position <- 9
  while (position + 11 <= n_bytes) {
    chunks_walked <- chunks_walked + 1
    if (chunks_walked > max_chunks) return(NULL)
    chunk_fields <- as.numeric(file_bytes[position:(position + 7)]) %*% field_weights
    data_length <- chunk_fields[1]
    chunk_last <- position + 11 + data_length
    if (data_length > 2147483647 || chunk_last > n_bytes) break
    checked_index <- match(chunk_fields[2], checked_codes)
    if (!is.na(checked_index)) {
      chunks_checked <- chunks_checked + 1
      keep_chunk <- FALSE
      if (chunks_checked <= max_checked_chunks) {
        chunk_data <- if (data_length > 0) file_bytes[(position + 8):(position + 7 + data_length)] else raw(0)
        checked <- check_png_metadata_chunk(names(checked_codes)[checked_index], chunk_data, budget_left)
        budget_left <- budget_left - checked$used
        keep_chunk <- checked$keep
      }
      if (!keep_chunk) dropped_ranges[[length(dropped_ranges) + 1]] <- c(position, chunk_last)
    }
    if (chunk_fields[2] == end_code) {
      reached_end <- TRUE
      break
    }
    position <- chunk_last + 1
  }
  # Without IEND, the copy ends where the walk stopped
  kept_through <- if (reached_end) n_bytes else position - 1
  if (length(dropped_ranges) == 0 && kept_through == n_bytes) return(file_bytes)
  dropped_ranges <- matrix(as.numeric(unlist(dropped_ranges)), ncol = 2, byrow = TRUE)
  kept_starts <- c(1, dropped_ranges[, 2] + 1)
  kept_ends <- c(dropped_ranges[, 1] - 1, kept_through)
  kept_pieces <- Map(function(kept_start, kept_end) {
    if (kept_start <= kept_end) file_bytes[kept_start:kept_end] else raw(0)
  }, kept_starts, kept_ends)
  do.call(c, unname(kept_pieces))
}

#' First frame of an image, a GIF frame drawn on a canvas that contains it
#'
#' A GIF frame may cover only part of the GIF's logical screen, or reach
#' beyond it. magick then reports the frame's size but returns pixel data for
#' the screen, so the frame is drawn on a canvas. The canvas covers both the
#' logical screen and the first frame, with the frame at its offset. A frame
#' that covers the screen exactly is used as it is. Any other image is used
#' at its own size, without a page its file may record, such as ImageMagick
#' writes after a crop.
#'
#' @param img A magick image, with its frames as read (not coalesced)
#' @param header The GIF's header from parse_image_header(), or NULL; without
#'   one, the frame is drawn on the logical screen only
#' @return A magick image with one frame
#' @noRd
first_frame_on_canvas <- function(img, header = NULL) {
  if (length(img) > 1) img <- img[1]
  if (!identical(magick::image_info(img)$format, "GIF")) return(magick::image_repage(img))
  if (is.null(header) || !identical(header$format, "gif")) return(magick::image_coalesce(img))
  canvas <- c(width = header$width, height = header$height)
  covers_screen <- all(header$screen == canvas) &&
    all(header$frame == c(left = 0, top = 0, canvas))
  if (covers_screen) return(img)
  frame <- header$frame
  img <- magick::image_page(img, sprintf("%.0fx%.0f+%.0f+%.0f", canvas[["width"]], canvas[["height"]],
                                         frame[["left"]], frame[["top"]]))
  magick::image_coalesce(img)
}

#' Read the image of a SNIC puzzle
#'
#' Reads the first frame of an image with magick; a GIF frame is drawn on a
#' canvas that covers the GIF's logical screen and the frame. With a pixel
#' limit, the format and size are read from
#' the file's header before anything is decoded, and the image is reduced to
#' the limit.
#'
#' @param image_path Path to the image file
#' @param max_image_pixels NULL for no limit, or the largest number of pixels
#'   the returned image may have. With a limit, only PNG, JPEG, GIF and BMP
#'   files are read, and an image with more than 16 times the limit is
#'   refused. A baseline JPEG with a single scan is decoded at a reduced scale
#'   (down to 1/8 of its width and height), so it may have up to 256 times the
#'   limit; with a limit below 65,536, a JPEG whose long side is more than the
#'   limit times its short side may be decoded at a larger scale, up to its
#'   full size.
#' @return A magick image with one frame
#' @noRd
read_snic_image <- function(image_path, max_image_pixels = NULL) {
  check_max_image_pixels(max_image_pixels)
  if (is.null(max_image_pixels)) {
    img <- magick::image_read(image_path, coalesce = FALSE)
    gif_header <- NULL
    if (identical(magick::image_info(img[1])$format, "GIF") && file.exists(image_path)) {
      # A GIF the header walk cannot read is drawn on its logical screen only
      gif_header <- parse_image_header(readBin(image_path, "raw", n = file.size(image_path)))
    }
    return(first_frame_on_canvas(img, gif_header))
  }

  file_bytes <- readBin(image_path, "raw", n = file.size(image_path))
  header <- parse_image_header(file_bytes)
  # The messages name no function: the reader is internal, and the Shiny app
  # shows only the first line, so that line has to stand on its own
  if (is.null(header)) {
    cli::cli_abort(c(
      "Could not read the size of the image; it must be a PNG, JPEG, GIF or BMP file.",
      "i" = "With a pixel limit, the size is read from the header of {.file {basename(image_path)}} before the image is decoded."
    ), call = NULL)
  }
  header_pixels <- header$width * header$height
  # An image is decoded whole, so it may have up to 16 times the limit.
  # libjpeg decodes a baseline JPEG with a single scan at down to 1/8 of its
  # width and height, so such a JPEG may have up to 256 times the limit
  largest_readable <- if (isTRUE(header$scaled_decode)) 256 * max_image_pixels else 16 * max_image_pixels
  if (header_pixels > largest_readable) {
    image_width <- format(header$width, scientific = FALSE)
    image_height <- format(header$height, scientific = FALSE)
    largest_label <- format(largest_readable, big.mark = ",", scientific = FALSE)
    limit_label <- format(max_image_pixels, big.mark = ",", scientific = FALSE)
    format_rule <- if (isTRUE(header$scaled_decode)) {
      "A baseline JPEG image with a single scan may have up to 256 times the limit."
    } else if (header$format == "jpeg") {
      "A JPEG image that is not baseline with a single scan may have up to 16 times the limit."
    } else {
      paste("A", toupper(header$format), "image may have up to 16 times the limit.")
    }
    cli::cli_abort(c(
      "The image has {image_width} x {image_height} pixels, more than the {largest_label} that can be read with a limit of {limit_label}.",
      "i" = format_rule
    ), call = NULL)
  }

  read_defines <- NULL
  if (header$format == "jpeg") {
    # ImageMagick reads APP13 segments with its own IPTC reader, which can
    # stop before the end of a segment, and libjpeg then looks for the next
    # marker inside bytes the header walk skipped. Without that reader,
    # libjpeg skips each segment by its length, as the walk does
    read_defines <- c("profile:skip" = "IPTC")
  }
  if (header$format == "png") {
    file_bytes <- png_without_unreadable_metadata(file_bytes)
    if (is.null(file_bytes)) {
      cli::cli_abort(c(
        "The image has more than 100,000 PNG chunks, more than can be checked with a pixel limit.",
        "i" = "With a pixel limit, the text and colour profile chunks of a PNG image are checked before it is decoded."
      ), call = NULL)
    }
  }
  if (header$format == "jpeg" && header_pixels > max_image_pixels) {
    # Ask libjpeg for the smallest scale that still covers the budget
    jpeg_target <- fit_pixel_budget(header$width, header$height, max_image_pixels)
    read_defines <- c(read_defines, "jpeg:size" = sprintf("%.0fx%.0f", jpeg_target$width, jpeg_target$height))
  }
  # ImageMagick decodes a temporary copy of the bytes the header was read
  # from, so the caller's path never reaches its file name parsing (magick
  # rewrites "png:" followed by a network path on Windows). The format prefix
  # makes it use the coder the header matched, and [0] reads only the first
  # frame.
  temp_path <- tempfile(fileext = paste0(".", header$format))
  if (!temp_path_is_readable_by_magick(temp_path)) {
    temp_dir <- tempdir()
    cli::cli_abort(c(
      "Cannot read a size-limited image through the temporary folder {.path {temp_dir}}.",
      "i" = "The temporary folder must be on a drive letter, not a network path."
    ), call = NULL)
  }
  on.exit(unlink(temp_path), add = TRUE)
  writeBin(file_bytes, temp_path)
  img <- first_frame_on_canvas(magick::image_read(
    paste0(header$format, ":", temp_path, "[0]"),
    defines = read_defines
  ), header)

  info <- magick::image_info(img)
  if (info$width * info$height > max_image_pixels) {
    fitted <- fit_pixel_budget(info$width, info$height, max_image_pixels)
    img <- magick::image_resize(img, sprintf("%.0fx%.0f!", fitted$width, fitted$height))
  }
  img
}

#' Load image for SNIC segmentation
#'
#' Loads an image via magick and converts to a numeric array suitable for
#' the snic package. Only the first frame of a multi-frame image is used.
#'
#' @param image_path Path to the image file (PNG, JPEG, etc.)
#' @param max_image_pixels NULL for no limit, or the largest number of pixels
#'   to segment; larger images are reduced to it (see
#'   \code{\link{generate_puzzle}})
#' @return List with:
#'   - array: numeric array (H, W, 3) with values in 0-1
#'   - width: image width in pixels
#'   - height: image height in pixels
#'
#' @keywords internal
load_image_for_snic <- function(image_path, max_image_pixels = NULL) {
  if (!has_magick()) {
    cli::cli_abort(c(
      "Package {.pkg magick} is required for SNIC puzzles.",
      "i" = "Install with: {.code install.packages('magick')}"
    ))
  }

  if (!file.exists(image_path)) {
    cli::cli_abort("Image file not found: {.file {image_path}}")
  }

  img <- read_snic_image(image_path, max_image_pixels)
  info <- magick::image_info(img)
  img_width <- info$width
  img_height <- info$height

  # magick's as.numeric() method returns an (H, W, channels) array in 0-1
  arr <- as.numeric(magick::image_data(img, channels = "rgb"))

  list(
    array = arr,
    width = img_width,
    height = img_height
  )
}

# ============================================================================
# Main Piece Generation
# ============================================================================

# put id:"snic_gen", label:"SNIC Generator", input:"snic_path", output:"pieces_raw"
#' Generate SNIC puzzle pieces
#'
#' Creates puzzle pieces using SNIC superpixel segmentation. Boundaries follow
#' natural features in the input image, creating image-aware puzzle pieces.
#'
#' @param seed Random seed for reproducibility
#' @param grid Number of target superpixels (single value)
#' @param size Canvas dimensions c(height, width) in mm
#' @param image_path Path to the image file
#' @param tabsize Tab size as percentage (0-100). Default: 6.
#' @param jitter Jitter percentage for tabs (default: 2)
#' @param compactness SNIC compactness parameter (higher = more regular shapes)
#' @param seed_type Seed grid type: "hexagonal", "rectangular", "diamond", "random"
#' @param min_tab_size Minimum absolute tab size (optional)
#' @param max_tab_size Maximum absolute tab size (optional)
#' @param fusion_groups Fusion group specification
#' @param fusion_style Style for fused edges
#' @param fusion_opacity Opacity for fusion regions
#' @param max_image_pixels NULL for no limit, or the largest number of pixels
#'   to segment (see \code{\link{generate_puzzle}})
#' @param cut_style How the cuts of a SNIC puzzle run between the points where
#'   pieces meet: "medium" (default) follows the picture and leaves out small
#'   detail, "fine" keeps more of it, "coarse" keeps less, and "straight" goes
#'   straight. Where simplified cuts would cross, they keep more detail.
#' @param merge_small Whether SNIC superpixels with less than a tenth of the mean
#'   area, and superpixels enclosed by another one, join a neighbour (default:
#'   TRUE). The puzzle can then have fewer pieces than superpixels.
#' @return List with pieces, canvas_size, type, parameters
#'
#' @keywords internal
generate_snic_pieces_internal <- function(seed, grid, size, image_path,
                                           tabsize = 6, jitter = 2,
                                           compactness = 0.5,
                                           seed_type = "hexagonal",
                                           min_tab_size = NULL,
                                           max_tab_size = NULL,
                                           fusion_groups = NULL,
                                           fusion_style = "none",
                                           fusion_opacity = 1.0,
                                           max_image_pixels = NULL,
                                           cut_style = "medium",
                                           merge_small = TRUE) {

  if (!is.character(cut_style) || length(cut_style) != 1 ||
        !cut_style %in% names(snic_cut_tolerances)) {
    cli::cli_abort("{.arg cut_style} must be one of {.val {names(snic_cut_tolerances)}}.")
  }
  if (!is.logical(merge_small) || length(merge_small) != 1 || is.na(merge_small)) {
    cli::cli_abort("{.arg merge_small} must be {.code TRUE} or {.code FALSE}.")
  }

  # Check dependencies

  if (!has_snic()) {
    cli::cli_abort(c(
      "Package {.pkg snic} is required for SNIC puzzles.",
      "i" = "Install with: {.code install.packages('snic')}"
    ))
  }
  # Determine target superpixel count
  n_target <- if (length(grid) == 1) grid[1] else grid[1]

  # Ensure size is c(height, width)
  if (length(size) == 1) {
    size <- c(size, size)
  }

  if (is.null(image_path) || !nzchar(image_path)) {
    # Synthetic mode: uniform canvas -> regular superpixel grid
    # Use 2 pixels per mm for reasonable resolution
    px_per_mm <- 2
    img_height <- max(round(size[1] * px_per_mm), 20)
    img_width  <- max(round(size[2] * px_per_mm), 20)
    arr <- array(0.5, dim = c(img_height, img_width, 3))
  } else {
    # Image mode: load actual image
    if (!has_magick()) {
      cli::cli_abort(c(
        "Package {.pkg magick} is required for image-based SNIC puzzles.",
        "i" = "Install with: {.code install.packages('magick')}"
      ))
    }
    cli::cli_progress_step("Loading image: {.file {basename(image_path)}}")
    img_data <- load_image_for_snic(image_path, max_image_pixels)
    img_height <- img_data$height
    img_width  <- img_data$width
    arr <- img_data$array
  }

  # Compute SNIC spacing from target piece count
  spacing <- round(sqrt(img_width * img_height / n_target))

  # Generate SNIC seeds
  cli::cli_progress_step("Generating SNIC seeds (spacing={spacing}, type={seed_type})...")
  seeds <- with_rng_seed(
    seed, snic::snic_grid(arr, type = seed_type, spacing = spacing)
  )

  # Run SNIC segmentation
  cli::cli_progress_step("Running SNIC segmentation (compactness={compactness})...")
  snic_result <- snic::snic(arr, seeds, compactness)

  # Extract label matrix (ensure 2D; some platforms return 3D array)
  labels <- snic::snic_get_seg(snic_result)
  if (is.array(labels) && length(dim(labels)) == 3) {
    labels <- labels[, , 1]
  }
  if (!is.matrix(labels)) {
    labels <- matrix(as.integer(labels), nrow = img_height, ncol = img_width)
  }
  n_superpixels <- length(unique(as.vector(labels)))
  cli::cli_progress_step("Segmentation complete: {n_superpixels} superpixels")

  # Trace the cuts between the superpixels and build the pieces
  cli::cli_progress_step("Tracing cuts and building pieces...")
  snic_pieces <- build_snic_pieces(labels, size, seed, tabsize, jitter,
                                   min_tab_size = min_tab_size,
                                   max_tab_size = max_tab_size,
                                   cut_style = cut_style,
                                   merge_small = merge_small)
  pieces <- snic_pieces$pieces
  actual_n_cells <- length(pieces)

  # Store parameters
  parameters <- list(
    seed = seed,
    grid = grid,
    size = size,
    tabsize = tabsize,
    jitter = jitter,
    n_target = n_target,
    actual_n_cells = actual_n_cells,
    compactness = compactness,
    seed_type = seed_type,
    cut_style = cut_style,
    merge_small = merge_small,
    image_path = image_path,
    image_width = img_width,
    image_height = img_height,
    min_tab_size = min_tab_size,
    max_tab_size = max_tab_size,
    fusion_style = fusion_style,
    fusion_opacity = fusion_opacity
  )

  # Handle fusion groups if specified
  fusion_data <- NULL
  if (!is.null(fusion_groups)) {
    puzzle_result <- list(
      pieces = pieces,
      type = "snic",
      parameters = parameters
    )
    fusion_data <- process_snic_fusion(puzzle_result, fusion_groups,
                                        fusion_style, fusion_opacity)
    if (!is.null(fusion_data)) {
      pieces <- fusion_data$pieces
    }
  }

  list(
    pieces = pieces,
    canvas_size = c(size[2], size[1]),  # Convert from c(height, width) to c(width, height)
    canvas_offset = c(0, 0),
    type = "snic",
    parameters = parameters,
    fusion_data = fusion_data,
    adjacency = snic_pieces$adjacency,
    edge_map = snic_pieces$edge_map
  )
}

#' Evaluate an expression with R's random numbers started from a seed
#'
#' The generator and its state in the session are the same afterwards.
#'
#' @param seed Number to start from
#' @param expr Expression to evaluate
#' @return The value of `expr`
#' @noRd
with_rng_seed <- function(seed, expr) {
  session_state <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  session_kind <- RNGkind()
  on.exit({
    if (is.null(session_state)) {
      suppressWarnings(RNGkind(session_kind[1], session_kind[2], session_kind[3]))
      rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", session_state, envir = globalenv())
    }
  })
  # set.seed() takes integers only; the other puzzle types take any number
  start <- if (is.finite(seed)) as.integer(seed %% .Machine$integer.max) else 0L
  set.seed(start, kind = "Mersenne-Twister",
           normal.kind = "Inversion", sample.kind = "Rejection")
  force(expr)
}

#' Process fusion groups for SNIC puzzle
#'
#' @param puzzle_result Puzzle result
#' @param fusion_groups Fusion specification
#' @param fusion_style Style for fused edges
#' @param fusion_opacity Opacity for fusion regions
#' @return Updated fusion data or NULL
#'
#' @keywords internal
process_snic_fusion <- function(puzzle_result, fusion_groups, fusion_style, fusion_opacity) {
  NULL
}

# SNIC neighbors are now handled by get_tessellation_neighbors() in adjacency_api.R
