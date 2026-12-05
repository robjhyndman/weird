# GLOSH scores

Compute Global-Local Outlier Score from Hierarchies. This is based on
hierarchical clustering, using core distances to the k-th nearest
neighbour. The resulting outlier score is a measure of how anomalous
each observation is. The function uses
`dbscan::`[`hdbscan`](https://michael.hahsler.net/dbscan/reference/hdbscan.html)
to do the calculation.

## Usage

``` r
glosh_scores(y, k = 10, ...)
```

## Arguments

- y:

  Numerical matrix or vector of data

- k:

  Number of neighbours to include, not counting the observation itself.
  Default: 10.

- ...:

  Additional arguments passed to
  `dbscan::`[`hdbscan`](https://michael.hahsler.net/dbscan/reference/hdbscan.html)

## Value

Numerical vector containing GLOSH values

## See also

`dbscan::`[`glosh`](https://michael.hahsler.net/dbscan/reference/glosh.html)

## Author

Rob J Hyndman

## Examples

``` r
y <- c(rnorm(49), 5)
glosh_scores(y)
#>  [1] 0.25154705 0.67687956 0.09603481 0.60646248 0.93177679 0.60566842
#>  [7] 0.00000000 0.18014922 0.80735966 0.17752388 0.24495082 0.09815173
#> [13] 0.81882320 0.08546009 0.50131783 0.08172376 0.11228464 0.83309958
#> [19] 0.50519908 0.00000000 0.48822586 0.56394750 0.61384820 0.92021349
#> [25] 0.31766284 0.72217063 0.33928478 0.17696118 0.86047286 0.76600209
#> [31] 0.00000000 0.73019769 0.39044145 0.63619673 0.85983481 0.22678531
#> [37] 0.09335878 0.51433284 0.74802615 0.61719421 0.59765596 0.08931476
#> [43] 0.14834338 0.08172376 0.00000000 0.66290292 0.68499615 0.10626566
#> [49] 0.73563681 0.96286952
```
