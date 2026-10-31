#' Read an image's type and size from its file header
#'
#' Reads only the first bytes of the file, so the pixel limit can be checked
#' before the image is loaded. The type comes from the file's first bytes,
#' not from its name.
#'
#' @param path Image file.
#'
#' @return `NULL` if the file is not a PNG, JPEG or TIFF; otherwise a list
#'   with `format` ("png", "jpeg" or "tiff"), `width` and `height` (pixels,
#'   `NA` if the header is damaged or cut off).
#' @noRd
image_header <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con))
  start <- readBin(con, "raw", 8)
  starts_with <- function(bytes) {
    length(start) >= length(bytes) && identical(start[seq_along(bytes)], as.raw(bytes))
  }

  if (starts_with(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))) {
    size <- png_size(con)
    format <- "png"
  } else if (starts_with(c(0xff, 0xd8, 0xff))) {
    size <- jpeg_size(con)
    format <- "jpeg"
  } else if (starts_with(c(0x49, 0x49, 0x2a, 0x00))) {
    size <- tiff_size(con, endian = "little")
    format <- "tiff"
  } else if (starts_with(c(0x4d, 0x4d, 0x00, 0x2a))) {
    size <- tiff_size(con, endian = "big")
    format <- "tiff"
  } else {
    return(NULL)
  }
  list(format = format, width = size[[1]], height = size[[2]])
}

# Each *_size() function gets the connection just after the first 8 bytes and
# returns c(width, height), or c(NA, NA) if the header is cut off or damaged.

#' PNG: width and height are the first two numbers of the IHDR chunk, which
#' comes right after the 8-byte signature (bytes 17 to 24).
#' @noRd
png_size <- function(con) {
  chunk <- readBin(con, "raw", 8)
  wh <- read_uint(con, 4, "big", n = 2)
  if (length(chunk) < 8 || rawToChar(chunk[5:8]) != "IHDR" || anyNA(wh)) {
    return(c(NA_real_, NA_real_))
  }
  wh
}

#' JPEG: the file is a list of segments, each starting with 0xFF and a marker
#' byte. The size is in the first "start of frame" segment (SOF0 to SOF15,
#' except 0xC4, 0xC8 and 0xCC): precision (1 byte), height, width.
#' @noRd
jpeg_size <- function(con) {
  seek(con, 2)
  sof <- as.raw(c(0xc0:0xc3, 0xc5:0xc7, 0xc9:0xcb, 0xcd:0xcf))
  repeat {
    byte <- readBin(con, "raw", 1)
    if (length(byte) == 0) break
    if (byte != as.raw(0xff)) next
    marker <- readBin(con, "raw", 1)
    while (length(marker) == 1 && marker == as.raw(0xff)) {
      marker <- readBin(con, "raw", 1)
    }
    if (length(marker) == 0 || marker %in% as.raw(c(0xd9, 0xda))) break
    # Markers without a length: TEM and RST0 to RST7.
    if (marker %in% as.raw(c(0x01, 0xd0:0xd7))) next
    len <- read_uint(con, 2, "big")
    if (is.na(len) || len < 2) break
    if (marker %in% sof) {
      readBin(con, "raw", 1)
      hw <- read_uint(con, 2, "big", n = 2)
      if (anyNA(hw)) break
      return(rev(hw))
    }
    skipped <- readBin(con, "raw", len - 2)
    if (length(skipped) < len - 2) break
  }
  c(NA_real_, NA_real_)
}

#' TIFF: bytes 5 to 8 give where the first image directory is. The directory
#' is a list of 12-byte entries (tag, type, count, value); tag 256 is the
#' width, tag 257 the height, stored as a 2-byte (type 3) or 4-byte (type 4)
#' number.
#' @noRd
tiff_size <- function(con, endian) {
  seek(con, 4)
  offset <- read_uint(con, 4, endian)
  if (is.na(offset)) return(c(NA_real_, NA_real_))
  seek(con, offset)
  n <- read_uint(con, 2, endian)
  size <- c(NA_real_, NA_real_)
  for (i in seq_len(if (is.na(n)) 0 else n)) {
    entry <- readBin(con, "raw", 12)
    if (length(entry) < 12) break
    tag <- read_uint(entry[1:2], 2, endian)
    type <- read_uint(entry[3:4], 2, endian)
    if (!tag %in% c(256, 257)) next
    value <- if (type == 3) read_uint(entry[9:10], 2, endian) else read_uint(entry[9:12], 4, endian)
    size[tag - 255] <- value
  }
  size
}

#' Read unsigned whole numbers of 2 or 4 bytes
#'
#' @param con Connection or raw vector.
#' @param size 2 or 4 bytes.
#' @param endian "big" or "little".
#' @param n How many numbers.
#' @return Numbers as double (4-byte numbers can be above R's integer
#'   range), or `NA` if there are too few bytes.
#' @noRd
read_uint <- function(con, size, endian, n = 1) {
  bytes <- readBin(con, "raw", size * n)
  if (length(bytes) < size * n) return(rep(NA_real_, n))
  if (endian == "big") {
    bytes <- unlist(lapply(seq_len(n), function(i) rev(bytes[(i - 1) * size + seq_len(size)])))
  }
  m <- matrix(as.numeric(bytes), nrow = size)
  colSums(m * 256^(seq_len(size) - 1))
}
