# Fashion-MNIST test images

The test set of 10,000 images from the Fashion-MNIST data, with 1000
images from each of ten classes of clothing items. The images are 28 x
28 greyscale versions of product photos from the online retailer
Zalando. The data are downloaded and returned.

## Usage

``` r
fetch_fashion_mnist()
```

## Format

A data frame with 10,000 rows and 3 columns:

- id:

  Index of the image in the Fashion-MNIST test set

- label:

  Class of clothing item

- pixels:

  A 10000 x 784 integer matrix of pixel intensities, from 0 (white) to
  255 (black), with one row per image. Each row contains the 28 x 28
  pixels of an image, stored row by row, so
  `matrix(pixels[i, ], nrow = 28, byrow = TRUE)` gives image `i`.

## Source

Xiao, H., Rasul, K., & Vollgraf, R. (2017). Fashion-MNIST: a novel image
dataset for benchmarking machine learning algorithms.
<https://github.com/zalandoresearch/fashion-mnist>

## Value

Data frame

## Details

The [fashion](https://pkg.robjhyndman.com/weird/reference/fashion.md)
data set contains the 1000 sneakers from these data, along with 10
images from other classes. The `id` column is the same in both data
sets.

## References

Hyndman, R J (2026) "That's weird: Anomaly detection using R", Chapter
14, <https://OTexts.com/weird/imagevideo.html>.

## See also

[fashion](https://pkg.robjhyndman.com/weird/reference/fashion.md)

## Examples

``` r
if (FALSE) { # \dontrun{
fashion_mnist <- fetch_fashion_mnist()
# Show the first image
image(
  matrix(fashion_mnist$pixels[1, ], nrow = 28)[, 28:1],
  col = grey.colors(256, start = 1, end = 0)
)
} # }
```
