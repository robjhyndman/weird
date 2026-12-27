# Bivariate kde tests
test_that("dist_kde2", {
  set.seed(123)
  x <- rnorm(200)
  y <- c(rnorm(100), rnorm(100, 5))
  dist <- dist_kde(cbind(x, y))
  H <- dist_data(dist)[[1]]$kde$H
  # Mean
  expect_identical(mean(dist), matrix(c(x = mean(x), y = mean(y)), nrow = 1))
  # Median
  expect_error(median(dist))
  # Variance
  covariance <- distributional::covariance(dist)
  if (is.list(covariance)) {
    covariance <- covariance[[1]]
  }
  expect_identical(
    covariance,
    (199 / 200) * cov(cbind(x, y)) + H
  )
  # Density
  at <- expand.grid(x = seq(-3, 3, by = 0.5), y = seq(-2, 10, by = 2)) |>
    as.matrix()
  expect_true(all(density(dist, at)[[1]] >= 0))
  # CDF
  expect_error(distributional::cdf(dist, at))
  # Quantiles
  p <- (1:19) / 20
  expect_error(quantile(dist, p))
  # Generate
  rand_dist <- distributional::generate(dist, times = 1e6)
  expect_equal(
    lapply(rand_dist, colMeans) |> unlist() |> matrix(nrow = 1),
    mean(dist),
    tolerance = 0.005
  )

  expect_error(distributional::skewness(dist))
  expect_error(distributional::kurtosis(dist))

  fmt <- format(dist)
  expect_true(grepl("^kde\\[2d", fmt))
  expect_true(grepl("H=", fmt))
})
