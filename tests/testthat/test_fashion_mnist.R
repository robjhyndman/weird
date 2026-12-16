test_that("fashion_mnist has 1000 images from each class", {
  skip_if(is.null(fashion_mnist_raw))
  expect_named(fashion_mnist_raw, c("id", "label", "pixels"))
  expect_equal(dim(fashion_mnist_raw$pixels), c(10000L, 784L))
  expect_equal(range(fashion_mnist_raw$pixels), c(0L, 255L))
  expect_equal(as.vector(table(fashion_mnist_raw$label)), rep(1000L, 10))
})

test_that("fashion_mnist is consistent with fashion", {
  skip_if(is.null(fashion_mnist_raw))
  same <- fashion_mnist_raw[fashion$id, ]
  expect_equal(same$id, fashion$id)
  expect_equal(same$label, fashion$label)
  expect_equal(same$pixels, fashion$pixels)
})

test_that("fetch_fashion_mnist() fetches the fashion_mnist file", {
  local_mocked_bindings(fetch_rds = function(name) name)
  expect_equal(fetch_fashion_mnist(), "fashion_mnist")
})
