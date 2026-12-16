#' DINOv2 embeddings of the Fashion-MNIST test images
#'
#' Embeddings of the 10,000 images in the Fashion-MNIST test set, computed using
#' the smallest version of the DINOv2 neural network. Each embedding is a vector
#' of 384 numbers describing an image, with similar images having similar
#' embeddings. The data also contain the embeddings of 50 sneakers after they have
#' been moved down by 1, 2, 3 or 4 pixels. The data are downloaded and returned.
#'
#' The images are available using [fetch_fashion_mnist()], and the [fashion] data
#' set contains some of them. The `id` column is the same in all three data sets.
#' Before computing the embeddings, the intensities were reversed to give a dark
#' item on a white background, and the images were enlarged to 224 x 224 pixels.
#' The embeddings are rounded to four decimal places.
#'
#' @format A data frame with 10,200 rows and 3 columns:
#' \describe{
#'   \item{id}{Index of the image in the Fashion-MNIST test set}
#'   \item{shift}{Number of pixels by which the image was moved down before the
#'     embedding was computed. The first 10,000 rows have `shift = 0`, and contain
#'     the images in order of `id`.}
#'   \item{embedding}{A 10200 x 384 numeric matrix, with one row per image}
#' }
#' @return Data frame
#' @references Hyndman, R J (2026) "That's weird: Anomaly detection using R", Chapter 14,
#' \url{https://OTexts.com/weird/imagevideo.html}.
#'
#' Oquab, M., Darcet, T., Moutakanni, T., et al. (2024). DINOv2: Learning robust
#' visual features without supervision. *Transactions on Machine Learning Research*.
#' \url{https://doi.org/10.48550/arXiv.2304.07193}
#' @examples
#' \dontrun{
#' fashion_dinov2 <- fetch_fashion_dinov2()
#' # Embeddings of the images in the fashion data set
#' fashion_dinov2$embedding[fashion$id, ]
#' }
#' @source Computed using the model at
#' \url{https://huggingface.co/facebook/dinov2-small}, with images from
#' \url{https://github.com/zalandoresearch/fashion-mnist}
#' @aliases fashion_dinov2
#' @seealso [fetch_fashion_mnist()], [fashion]
#' @export
fetch_fashion_dinov2 <- function() {
  fetch_rds("fashion_dinov2")
}
