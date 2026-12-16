# DINOv2 embeddings of the Fashion-MNIST test images

Embeddings of the 10,000 images in the Fashion-MNIST test set, computed
using the smallest version of the DINOv2 neural network. Each embedding
is a vector of 384 numbers describing an image, with similar images
having similar embeddings. The data also contain the embeddings of 50
sneakers after they have been moved down by 1, 2, 3 or 4 pixels. The
data are downloaded and returned.

## Usage

``` r
fetch_fashion_dinov2()
```

## Format

A data frame with 10,200 rows and 3 columns:

- id:

  Index of the image in the Fashion-MNIST test set

- shift:

  Number of pixels by which the image was moved down before the
  embedding was computed. The first 10,000 rows have `shift = 0`, and
  contain the images in order of `id`.

- embedding:

  A 10200 x 384 numeric matrix, with one row per image

## Source

Computed using the model at
<https://huggingface.co/facebook/dinov2-small>, with images from
<https://github.com/zalandoresearch/fashion-mnist>

## Value

Data frame

## Details

The images are available using
[`fetch_fashion_mnist()`](https://pkg.robjhyndman.com/weird/reference/fetch_fashion_mnist.md),
and the
[fashion](https://pkg.robjhyndman.com/weird/reference/fashion.md) data
set contains some of them. The `id` column is the same in all three data
sets. Before computing the embeddings, the intensities were reversed to
give a dark item on a white background, and the images were enlarged to
224 x 224 pixels. The embeddings are rounded to four decimal places.

## References

Hyndman, R J (2026) "That's weird: Anomaly detection using R", Chapter
14, <https://OTexts.com/weird/imagevideo.html>.

Oquab, M., Darcet, T., Moutakanni, T., et al. (2024). DINOv2: Learning
robust visual features without supervision. *Transactions on Machine
Learning Research*. <https://doi.org/10.48550/arXiv.2304.07193>

## See also

[`fetch_fashion_mnist()`](https://pkg.robjhyndman.com/weird/reference/fetch_fashion_mnist.md),
[fashion](https://pkg.robjhyndman.com/weird/reference/fashion.md)

## Examples

``` r
if (FALSE) { # \dontrun{
fashion_dinov2 <- fetch_fashion_dinov2()
# Embeddings of the images in the fashion data set
fashion_dinov2$embedding[fashion$id, ]
} # }
```
