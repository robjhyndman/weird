# Load fetch datasets from data-raw if available (source tree only, not in
# installed package). Tests that use these objects should skip_if(is.null(.)).
air_quality_raw <- if (file.exists("../../data-raw/air_quality.rds")) {
  readRDS("../../data-raw/air_quality.rds")
} else {
  NULL
}

wine_reviews_raw <- if (file.exists("../../data-raw/wine_reviews.rds")) {
  readRDS("../../data-raw/wine_reviews.rds")
} else {
  NULL
}

oz_books_raw <- if (file.exists("../../data-raw/oz_books.rds")) {
  readRDS("../../data-raw/oz_books.rds")
} else {
  NULL
}

fashion_mnist_raw <- if (file.exists("../../data-raw/fashion_mnist.rds")) {
  readRDS("../../data-raw/fashion_mnist.rds")
} else {
  NULL
}

fashion_dinov2_raw <- if (file.exists("../../data-raw/fashion_dinov2.rds")) {
  readRDS("../../data-raw/fashion_dinov2.rds")
} else {
  NULL
}

chewing_gum_raw <- if (file.exists("../../data-raw/chewing_gum.rds")) {
  readRDS("../../data-raw/chewing_gum.rds")
} else {
  NULL
}

# Create an empty temporary directory that is deleted when the calling test ends
local_temp_dir <- function(env = parent.frame()) {
  dir <- tempfile()
  dir.create(dir)
  do.call(
    on.exit,
    list(bquote(unlink(.(dir), recursive = TRUE)), add = TRUE),
    envir = env
  )
  dir
}
