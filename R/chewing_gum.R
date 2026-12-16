#' Chewing gum images with defects
#'
#' Greyscale images of 603 pieces of chewing gum, from the VisA data set for
#' finding defects in manufactured items. There are 503 images of normal pieces,
#' and 100 images of pieces with defects such as missing corners, missing
#' chunks, scratches, cracks and spots. Each defective image has a mask showing
#' the location of the defects. The data are downloaded and returned.
#'
#' The original colour photographs have been converted to greyscale, reduced in
#' size, and registered so that the edges of the gum are in the same place in
#' every image. Five of the original photographs were upside down, and have been
#' rotated. The `set` column contains the split into training and test images
#' used in the VisA benchmark, where the training images are all normal.
#'
#' @format A data frame with 603 rows and 6 columns:
#' \describe{
#'   \item{id}{Image number}
#'   \item{set}{Either `"train"` or `"test"`}
#'   \item{defect}{`TRUE` if the piece of gum has a defect}
#'   \item{type}{Types of defect, separated by commas, or `"normal"`}
#'   \item{pixels}{A 603 x 7080 integer matrix of pixel intensities, from 0
#'     (black) to 255 (white), with one row per image. Each row contains the
#'     60 x 118 pixels of an image, stored column by column, so
#'     `matrix(pixels[i, ], nrow = 60)` gives image `i`.}
#'   \item{mask}{A 603 x 7080 logical matrix, stored in the same way as
#'     `pixels`, which is `TRUE` for pixels that are part of a defect.}
#' }
#' @return Data frame
#' @references Hyndman, R J (2026) "That's weird: Anomaly detection using R", Chapter 14,
#' \url{https://OTexts.com/weird/imagevideo.html}.
#' @examples
#' \dontrun{
#' chewing_gum <- fetch_chewing_gum()
#' # Show a piece of gum with a missing chunk
#' image(
#'   t(matrix(chewing_gum$pixels[508, ], nrow = 60))[, 60:1],
#'   col = grey.colors(256, start = 0, end = 1)
#' )
#' }
#' @source Zou, Y., Jeong, J., Pemula, L., Zhang, D., & Dabeer, O. (2022).
#' SPot-the-Difference self-supervised pre-training for anomaly detection and
#' segmentation. *European Conference on Computer Vision*, 392--408.
#' \url{https://github.com/amazon-science/spot-diff}. The VisA data are released
#' under the [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) licence.
#' @aliases chewing_gum
#' @export
fetch_chewing_gum <- function() {
  fetch_rds("chewing_gum")
}
