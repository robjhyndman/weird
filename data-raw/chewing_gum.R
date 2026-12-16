# Chewing gum images from the VisA data set (Zou et al., 2022), CC BY 4.0
# https://github.com/amazon-science/spot-diff
# Usage: Rscript data-raw/chewing_gum.R <path to unpacked VisA_20220922.tar>
# The images are converted to greyscale and reduced by averaging 4 x 4 blocks.
# They are then registered: each piece of gum is rotated, shifted and scaled so
# that its edges fall in the same place in every image, on a 60 x 118 grid.
# Images that are upside down are rotated by 180 degrees.
# The same transformation is applied to the masks showing the defects.
# The resulting data-raw/chewing_gum.rds is downloaded by fetch_chewing_gum().

path <- commandArgs(trailingOnly = TRUE)[1]
height <- 60
width <- 118
margin <- 0.04 # Background shown on each side, as a proportion of the gum size
block <- 4

anno <- read.csv(file.path(path, "chewinggum/image_anno.csv"))
split <- read.csv(file.path(path, "split_csv/1cls.csv"))
split <- split[split$object == "chewinggum", ]

# Average non-overlapping block x block cells of a matrix
downsample <- function(x) {
  nr <- nrow(x) %/% block
  nc <- ncol(x) %/% block
  x <- x[seq_len(nr * block), seq_len(nc * block)]
  apply(array(x, c(block, nr, block, nc)), c(2, 4), mean)
}
# Bilinear interpolation of a matrix at given (row, column) positions
interpolate <- function(x, r, c) {
  r <- pmin(pmax(r, 1), nrow(x) - 0.001)
  c <- pmin(pmax(c, 1), ncol(x) - 0.001)
  r0 <- floor(r)
  c0 <- floor(c)
  a <- r - r0
  b <- c - c0
  (1 - a) *
    (1 - b) *
    x[cbind(r0, c0)] +
    a * (1 - b) * x[cbind(r0 + 1, c0)] +
    (1 - a) * b * x[cbind(r0, c0 + 1)] +
    a * b * x[cbind(r0 + 1, c0 + 1)]
}
# Robust (Theil-Sen) slope of an edge
edge_slope <- function(y, x) {
  pairs <- utils::combn(length(x), 2)
  median((y[pairs[1, ]] - y[pairs[2, ]]) / (x[pairs[1, ]] - x[pairs[2, ]]))
}

register <- function(i) {
  img <- jpeg::readJPEG(file.path(path, anno$image[i]))
  grey <- downsample(0.299 * img[,, 1] + 0.587 * img[,, 2] + 0.114 * img[,, 3])
  # Bright pixels near the centre of the gum
  gum <- which(grey > 0.45, arr.ind = TRUE)
  mid <- apply(gum, 2, median)
  gum <- gum[abs(gum[, 1] - mid[1]) < 80 & abs(gum[, 2] - mid[2]) < 120, ]
  rotate <- function(theta) {
    list(
      x = gum[, 2] * cos(theta) + gum[, 1] * sin(theta),
      y = -gum[, 2] * sin(theta) + gum[, 1] * cos(theta)
    )
  }
  # Initial angle from the first principal component, then refined using the
  # slopes of the top and bottom edges
  e <- eigen(cov(gum))$vectors[, 1]
  theta <- atan(e[1] / e[2])
  for (iter in 1:2) {
    u <- rotate(theta)
    limits <- quantile(u$x, c(0.15, 0.85))
    inside <- round(u$x) > limits[1] & round(u$x) < limits[2]
    top <- tapply(u$y[inside], round(u$x[inside]), min)
    bottom <- tapply(u$y[inside], round(u$x[inside]), max)
    at <- as.numeric(names(top))
    theta <- theta + mean(c(edge_slope(top, at), edge_slope(bottom, at)))
  }
  # Median position of each edge
  u <- rotate(theta)
  y1 <- median(tapply(u$y, round(u$x), min))
  y2 <- median(tapply(u$y, round(u$x), max))
  x1 <- median(tapply(u$x, round(u$y), min))
  x2 <- median(tapply(u$x, round(u$y), max))
  grid <- expand.grid(
    y = y1 + (y2 - y1) * seq(-margin, 1 + margin, length.out = height),
    x = x1 + (x2 - x1) * seq(-margin, 1 + margin, length.out = width)
  )
  r <- grid$x * sin(theta) + grid$y * cos(theta)
  c <- grid$x * cos(theta) - grid$y * sin(theta)
  mask <- rep(FALSE, height * width)
  if (nzchar(anno$mask[i])) {
    m <- png::readPNG(file.path(path, anno$mask[i]))
    if (length(dim(m)) == 3) {
      m <- m[,, 1]
    }
    mask <- interpolate(downsample((m > 0) * 1), r, c) > 0.5
  }
  pixels <- as.integer(round(255 * interpolate(grey, r, c)))
  # Five images are upside down, with the top of the gum lighter than the bottom.
  # Reversing the vector of pixels rotates the image by 180 degrees.
  row <- rep(seq_len(height), width)
  if (mean(pixels[row <= height / 2]) > mean(pixels[row > height / 2])) {
    pixels <- rev(pixels)
    mask <- rev(mask)
  }
  list(pixels = pixels, mask = mask)
}
out <- lapply(seq_len(nrow(anno)), register)
chewing_gum <- tibble::tibble(
  id = seq_len(nrow(anno)),
  set = split$split[match(anno$image, split$image)],
  defect = nzchar(anno$mask),
  type = anno$label,
  pixels = do.call(rbind, lapply(out, function(x) x$pixels)),
  mask = do.call(rbind, lapply(out, function(x) x$mask))
)
saveRDS(chewing_gum, "data-raw/chewing_gum.rds", compress = "xz")
