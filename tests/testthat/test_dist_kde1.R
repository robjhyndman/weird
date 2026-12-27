# Univariate kde tests
test_that("dist_kde1", {
  set.seed(123)
  x <- rnorm(100)
  y <- c(rnorm(100), rnorm(100, 5))
  dist <- dist_kde(list(x, y))
  # Mean
  expect_identical(mean(dist), c(mean(x), mean(y)))
  # Median
  expect_equal(median(dist), quantile(dist, 0.5))
  # Variance
  expect_identical(distributional::variance(dist) > 0, c(TRUE, TRUE))
  # Density
  at <- seq(-4, 10, by = 1)
  expect_identical(lengths(density(dist, at)), c(15L, 15L))
  # CDF
  expect_identical(lengths(distributional::cdf(dist, at)), c(15L, 15L))
  # Quantiles
  p <- (1:19) / 20
  expect_identical(lengths(quantile(dist, p = p)), c(19L, 19L))
  # Generate
  rand_dist <- distributional::generate(dist, times = 1e6)
  expect_equal(
    lapply(rand_dist, mean) |> unlist(),
    mean(dist),
    tolerance = 0.005
  )
  expect_equal(
    lapply(rand_dist, var) |> unlist(),
    distributional::variance(dist),
    tolerance = 0.005
  )
})

test_that("dist_kde log_density", {
  set.seed(123)
  dist <- dist_kde(rnorm(100))
  at <- seq(-4, 4, by = 1)
  ld <- distributional:::log_density(dist, at)
  # log_density equals log(density)
  expect_equal(ld[[1]], log(density(dist, at)[[1]]))
  # Returns -Inf where density is zero
  expect_equal(distributional:::log_density(dist, -100)[[1]], -Inf)
  expect_true(is.numeric(distributional::skewness(dist)[[1]]))
  expect_true(is.numeric(distributional::kurtosis(dist)[[1]]))
  # Excess kurtosis of a large normal sample should be near 0
  set.seed(42)
  dist_large <- dist_kde(rnorm(10000))
  expect_equal(distributional::kurtosis(dist_large)[[1]], 0, tolerance = 0.1)
  fmt <- format(dist)
  expect_true(grepl("^kde\\[1d", fmt))
  expect_true(grepl("h=", fmt))
})

test_that("dist_kde respects explicit h bandwidth", {
  set.seed(1)
  x <- rnorm(100)
  d_narrow <- dist_kde(x, h = 0.1)
  d_wide <- dist_kde(x, h = 2.0)
  # Wider bandwidth inflates the variance of the KDE
  expect_gt(
    distributional::variance(d_wide)[[1]],
    distributional::variance(d_narrow)[[1]]
  )
})

test_that("dist_kde method parameter accepts all four variants", {
  set.seed(1)
  x <- rnorm(200)
  expect_no_error(dist_kde(x, method = "normal"))
  expect_no_error(dist_kde(x, method = "robust"))
  expect_no_error(dist_kde(x, method = "plugin"))
  expect_no_error(dist_kde(x, method = "lookout"))
})

test_that("dist_kde hdr", {
  # Custom hdr method used when n >= 200
  set.seed(123)
  dist_large <- dist_kde(rnorm(1000))
  h <- distributional::hdr(dist_large, size = 50)
  expect_s3_class(h, "hdr")
  # Fallback to default when n < 200
  dist_small <- dist_kde(rnorm(199))
  h_small <- distributional::hdr(dist_small, size = 50)
  expect_s3_class(h_small, "hdr")
  # The two should be relatively similar
  expect_equal(h, h_small, tolerance = 0.25)
})

test_that("each distribution in a vector gives the same results as it does alone", {
  dists <- dist_kde(
    list(c(0, 1, 3, 7), c(2, 2.5, 4), c(-1, 0, 0.5, 5, 6)),
    h = 0.8
  )
  each <- lapply(seq_along(dists), function(i) dists[i])
  p <- c(0.1, 0.5, 0.9)
  at <- c(-1, 0.5, 4, NA)
  expect_equal(format(dists), vapply(each, format, character(1)))
  expect_equal(density(dists, at), lapply(each, \(d) density(d, at)[[1]]))
  expect_equal(
    distributional::cdf(dists, at),
    lapply(each, \(d) distributional::cdf(d, at)[[1]])
  )
  expect_equal(quantile(dists, p), lapply(each, \(d) quantile(d, p)[[1]]))
  for (f in list(
    mean,
    median,
    distributional::variance,
    distributional::skewness,
    distributional::kurtosis
  )) {
    expect_equal(f(dists), vapply(each, f, numeric(1)))
  }
  hdrs <- distributional::hdr(dists, 90)
  for (i in seq_along(each)) {
    expect_equal(hdrs[i], distributional::hdr(each[[i]], 90))
  }
  samples <- distributional::generate(dists, 5)
  expect_equal(lengths(samples), rep(5L, 3))
})

test_that("dist_kde can be combined with other distributions", {
  kde <- dist_kde(c(1, 2, 4), h = 1)
  dists <- c(distributional::dist_normal(), kde)
  expect_equal(format(dists), c("N(0, 1)", "kde[1d, h=1]"))
  expect_equal(density(dists, 1)[2], density(kde, 1))
  expect_equal(mean(dists), c(0, 7 / 3))
  expect_null(dist_data(dists)[[1]]$kde)
  expect_equal(c(dist_data(dists)[[2]]$kde$x), c(1, 2, 4))
})
