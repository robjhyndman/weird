test_that("chewing_gum has expected dimensions and column names", {
  skip_if(is.null(chewing_gum_raw))
  expect_named(
    chewing_gum_raw,
    c("id", "set", "defect", "type", "pixels", "mask")
  )
  expect_equal(dim(chewing_gum_raw$pixels), c(603L, 7080L))
  expect_equal(dim(chewing_gum_raw$mask), c(603L, 7080L))
  expect_equal(sum(chewing_gum_raw$defect), 100L)
})

test_that("chewing_gum masks and types match the defects", {
  skip_if(is.null(chewing_gum_raw))
  expect_equal(rowSums(chewing_gum_raw$mask) > 0, chewing_gum_raw$defect)
  expect_equal(chewing_gum_raw$type != "normal", chewing_gum_raw$defect)
  expect_equal(sum(chewing_gum_raw$defect[chewing_gum_raw$set == "train"]), 0L)
})

test_that("chewing_gum images are registered", {
  skip_if(is.null(chewing_gum_raw))
  normal <- chewing_gum_raw$pixels[!chewing_gum_raw$defect, ]
  r <- cor(t(chewing_gum_raw$pixels), apply(normal, 2, median))
  expect_gt(min(r), 0.9)
})

test_that("fetch_chewing_gum() fetches the chewing_gum file", {
  local_mocked_bindings(fetch_rds = function(name) name)
  expect_equal(fetch_chewing_gum(), "chewing_gum")
})
