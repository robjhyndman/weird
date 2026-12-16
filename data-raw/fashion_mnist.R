# Fashion-MNIST test set (Xiao, Rasul & Vollgraf, 2017)
# https://github.com/zalandoresearch/fashion-mnist (MIT licence)
# All 10,000 images from all ten classes, in the original order.
# The resulting data-raw/fashion_mnist.rds is downloaded by fetch_fashion_mnist().

base <- "https://raw.githubusercontent.com/zalandoresearch/fashion-mnist/master/data/fashion/"
read_idx <- function(file) {
  con <- gzcon(url(paste0(base, file), "rb"))
  on.exit(close(con))
  magic <- readBin(con, "integer", n = 1, size = 4, endian = "big")
  ndim <- magic %% 256
  dims <- readBin(con, "integer", n = ndim, size = 4, endian = "big")
  x <- readBin(con, "integer", n = prod(dims), size = 1, signed = FALSE)
  if (ndim == 3) matrix(x, nrow = dims[1], byrow = TRUE) else x
}
pixels <- read_idx("t10k-images-idx3-ubyte.gz")
label <- read_idx("t10k-labels-idx1-ubyte.gz")
classes <- c(
  "T-shirt", "Trousers", "Pullover", "Dress", "Coat",
  "Sandal", "Shirt", "Sneaker", "Bag", "Ankle boot"
)
fashion_mnist <- tibble::tibble(
  id = seq_along(label),
  label = factor(classes[label + 1], levels = classes),
  pixels = pixels
)
saveRDS(fashion_mnist, "data-raw/fashion_mnist.rds", compress = "xz")
