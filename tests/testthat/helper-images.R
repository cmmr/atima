# The width and height of a TIFF, from its first directory.
ragg_tiff_size <- function (path) {
  b   <- readBin(path, "raw", file.size(path))
  u16 <- function (at) sum(as.integer(b[at + 1:2]) * c(1, 256))
  u32 <- function (at) sum(as.integer(b[at + 1:4]) * c(1, 256, 65536, 16777216))
  ifd <- u32(4)
  n   <- u16(ifd)
  out <- c(NA, NA)
  for (i in seq_len(n)) {
    e <- ifd + 2 + (i - 1) * 12
    tag <- u16(e); type <- u16(e + 2)
    val <- if (type == 3) u16(e + 8) else u32(e + 8)
    if (tag == 256) out[1] <- val
    if (tag == 257) out[2] <- val
  }
  out
}
