test_that("fashion_dinov2 has an embedding for every image", {
  skip_if(is.null(fashion_dinov2_raw))
  expect_named(fashion_dinov2_raw, c("id", "shift", "embedding"))
  expect_equal(dim(fashion_dinov2_raw$embedding), c(10200L, 384L))
  expect_false(anyNA(fashion_dinov2_raw$embedding))
  expect_equal(fashion_dinov2_raw$id[1:10000], 1:10000)
  expect_equal(
    as.vector(table(fashion_dinov2_raw$shift)),
    c(10000L, rep(50L, 4))
  )
})

test_that("shifted images in fashion_dinov2 are the same sneakers for each shift", {
  skip_if(is.null(fashion_dinov2_raw))
  id <- split(fashion_dinov2_raw$id, fashion_dinov2_raw$shift)[-1]
  expect_length(unique(id), 1)
  expect_true(all(id[[1]] %in% fashion$id[!fashion$planted]))
})

test_that("fetch_fashion_dinov2() fetches the fashion_dinov2 file", {
  local_mocked_bindings(fetch_rds = function(name) name)
  expect_equal(fetch_fashion_dinov2(), "fashion_dinov2")
})
