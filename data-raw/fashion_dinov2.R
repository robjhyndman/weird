# DINOv2 embeddings of the Fashion-MNIST test set (Oquab et al, 2024)
# Model: https://huggingface.co/facebook/dinov2-small (Apache 2.0 licence)
# All 10,000 images, plus 50 sneakers moved down by 1 to 4 pixels.
# The resulting data-raw/fashion_dinov2.rds is downloaded by fetch_fashion_dinov2().
# Needs the reticulate package, and the Python packages torch and transformers.

library(reticulate)
py_require(c("torch", "transformers"))
torch <- import("torch")
transformers <- import("transformers")
dino <- transformers$AutoModel$from_pretrained(
  "facebook/dinov2-small",
  revision = "ed25f3a31f01632728cabb09d1542f84ab7b0056"
)
invisible(dino$eval())

# Embeddings of images given as rows of a matrix with 784 columns
embed_images <- function(pixels, batch = 64) {
  n <- nrow(pixels)
  # An n x 28 x 28 array, with a dark item on a white background
  img <- aperm(array(1 - t(pixels) / 255, c(28, 28, n)), c(3, 2, 1))
  # Copy to three colour channels, enlarge, and standardise as for the training images
  x <- torch$tensor(img, dtype = torch$float32)$unsqueeze(1L)
  mu <- torch$tensor(c(0.485, 0.456, 0.406))$view(1L, 3L, 1L, 1L)
  s <- torch$tensor(c(0.229, 0.224, 0.225))$view(1L, 3L, 1L, 1L)
  lapply(seq(1, n, by = batch), \(i) {
    xb <- x$narrow(0L, as.integer(i - 1), as.integer(min(batch, n - i + 1)))
    xb <- torch$nn$functional$interpolate(
      xb$expand(-1L, 3L, -1L, -1L),
      size = list(224L, 224L),
      mode = "bilinear"
    )
    with(torch$no_grad(), dino(pixel_values = (xb - mu) / s))$pooler_output$numpy()
  }) |>
    do.call(what = rbind)
}

fashion_mnist <- readRDS("data-raw/fashion_mnist.rds")
load("data/fashion.rda")

# Move an image (a row of 784 intensities) down by s pixels
shift_down <- function(x, s) {
  img <- matrix(x, 28, 28, byrow = TRUE)
  img <- rbind(matrix(0, s, 28), img[seq_len(28 - s), ])
  c(t(img))
}
# Random choice of 50 sneakers with at least four empty rows below them
bottom <- apply(fashion$pixels / 255 > 0.1, 1, \(x) {
  max(which(rowSums(matrix(x, 28, 28, byrow = TRUE)) > 0))
})
set.seed(1967)
moved <- sample(which(!fashion$planted & bottom <= 24), 50)

embedding <- rbind(
  embed_images(fashion_mnist$pixels),
  do.call(
    rbind,
    lapply(1:4, \(s) {
      embed_images(t(apply(fashion$pixels[moved, ], 1, shift_down, s = s)))
    })
  )
)
fashion_dinov2 <- tibble::tibble(
  id = c(fashion_mnist$id, rep(fashion$id[moved], 4)),
  shift = rep(0:4, c(nrow(fashion_mnist), rep(50, 4))),
  embedding = round(embedding, 4)
)
saveRDS(fashion_dinov2, "data-raw/fashion_dinov2.rds", compress = "xz")
