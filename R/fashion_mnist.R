#' Fashion-MNIST test images
#'
#' The test set of 10,000 images from the Fashion-MNIST data, with 1000 images
#' from each of ten classes of clothing items. The images are 28 x 28 greyscale
#' versions of product photos from the online retailer Zalando. The data are
#' downloaded and returned.
#'
#' The [fashion] data set contains the 1000 sneakers from these data, along with
#' 10 images from other classes. The `id` column is the same in both data sets.
#'
#' @format A data frame with 10,000 rows and 3 columns:
#' \describe{
#'   \item{id}{Index of the image in the Fashion-MNIST test set}
#'   \item{label}{Class of clothing item}
#'   \item{pixels}{A 10000 x 784 integer matrix of pixel intensities, from 0
#'     (white) to 255 (black), with one row per image. Each row contains the
#'     28 x 28 pixels of an image, stored row by row, so
#'     `matrix(pixels[i, ], nrow = 28, byrow = TRUE)` gives image `i`.}
#' }
#' @return Data frame
#' @references Hyndman, R J (2026) "That's weird: Anomaly detection using R", Chapter 14,
#' \url{https://OTexts.com/weird/imagevideo.html}.
#' @examples
#' \dontrun{
#' fashion_mnist <- fetch_fashion_mnist()
#' # Show the first image
#' image(
#'   matrix(fashion_mnist$pixels[1, ], nrow = 28)[, 28:1],
#'   col = grey.colors(256, start = 1, end = 0)
#' )
#' }
#' @source Xiao, H., Rasul, K., & Vollgraf, R. (2017). Fashion-MNIST: a novel
#' image dataset for benchmarking machine learning algorithms.
#' \url{https://github.com/zalandoresearch/fashion-mnist}
#' @aliases fashion_mnist
#' @seealso [fashion]
#' @export
fetch_fashion_mnist <- function() {
  fetch_rds("fashion_mnist")
}
