#' Create distributional object based on a kernel density estimate
#'
#' Creates a distributional object using a kernel density estimate with a
#' Gaussian kernel obtained from the \code{\link[ks]{kde}()} function. The bandwidth
#' can be specified; otherwise the \code{\link{kde_bandwidth}()} function is used.
#' The cdf, quantiles and moments are consistent with the kde. Generating
#' random values from the kde is equivalent to a smoothed bootstrap.
#'
#' @param y Numerical vector or matrix of data, or a list of such objects. If a
#' list is provided, then all objects should be of the same dimension. e.g.,
#' all vectors, or all matrices with the same number of columns.
#' @param h Bandwidth for univariate distribution. Ignored if `y` has 2 or more
#' columns. If `NULL`, the \code{\link{kde_bandwidth}} function is used.
#' @param H Bandwidth matrix for multivariate distribution. If `NULL`,
#' the \code{\link{kde_bandwidth}} function is used.
#' @param method The method of bandwidth estimation to use. See [kde_bandwidth()]
#' for details. Ignored if `h` or `H` are specified.
#' @param ... Other arguments are passed to \code{\link[ks]{kde}}.
#' @return A distributional object of class `dist_kde`.
#' @references Hyndman, R J (2026) "That's weird: Anomaly detection using R", Section 2.9 and 3.9,
#' \url{https://OTexts.com/weird/}.
#' @examples
#' dist_kde(c(rnorm(200), rnorm(100, 5)))
#' dist_kde(cbind(rnorm(200), rnorm(200, 5)), binned = TRUE)
#' @export

dist_kde <- function(
  y,
  h = NULL,
  H = NULL,
  method = c("robust", "normal", "plugin", "scv", "lookout"),
  ...
) {
  method <- match.arg(method)
  if (!is.list(y)) {
    y <- list(y)
  } else if (is.data.frame(y)) {
    y <- list(as.matrix(y))
  }
  d <- unlist(lapply(y, function(u) NCOL(u)))
  if (!all(d == d[1])) {
    stop("All data sets must have the same dimension")
  }
  y <- vctrs::as_list_of(y, .ptype = vctrs::vec_ptype(y[[1]]))
  # Estimate density using ks::kde
  density <- lapply(
    y,
    function(u) {
      u <- na.omit(u)
      stopifnot(NROW(u) > 0)
      if (NCOL(u) == 1L) {
        if (is.null(h)) {
          if (!is.null(H)) {
            if (!identical(dim(H), c(1L, 1L))) {
              stop("H must be a 1x1 matrix for univariate data")
            }
            stopifnot(H > 0)
            h <- sqrt(H)
          } else {
            h <- kde_bandwidth(u, method = method)
          }
        }
        stopifnot(h > 0)
        ks::kde(x = u, h = as.vector(h), ...)
      } else {
        if (is.null(H)) {
          H <- kde_bandwidth(u, method = method)
        } else {
          if (!identical(dim(H), c(NCOL(u), NCOL(u)))) {
            stop(
              "H must be a square matrix with dimension equal to the number of columns of y"
            )
          }
          # Check H is positive definite
          if (!all(eigen(H)$values > 0)) {
            stop("H must be positive definite")
          }
        }
        ks::kde(x = u, H = H, ...)
      }
    }
  )
  # Convert to distributional object
  distributional::new_dist(kde = density, class = "dist_kde")
}

# The methods below are called in two ways. Up to version 0.9.0, distributional
# calls a method once for each distribution, where `x$kde` is a single `ks::kde`
# object, and the other argument contains all the points. Later versions call it
# once for all distributions, where `x$kde` is a list of `ks::kde` objects, each
# paired with one value (or row) of the other argument.

is_single_kde <- function(x) {
  inherits(x$kde, "kde")
}

# Apply f(kde) to every estimate. `combine` is used for a list of results
kde_map <- function(x, f, combine = unlist) {
  if (is_single_kde(x)) f(x$kde) else combine(lapply(x$kde, f))
}

# Apply f(kde, arg), which gives one number for each value (or row) of `arg`.
# The same estimate is repeated for each point, so f is called once for each run
# of identical estimates
kde_map_points <- function(x, arg, f) {
  if (is_single_kde(x)) {
    return(f(x$kde, arg))
  }
  n <- length(x$kde)
  arg <- vctrs::vec_recycle(arg, n)
  same <- vapply(
    seq_len(n)[-1],
    function(i) identical(x$kde[[i]], x$kde[[i - 1]]),
    logical(1L)
  )
  run <- cumsum(c(TRUE, !same))[seq_len(n)]
  out <- lapply(unname(split(seq_len(n), run)), function(i) {
    f(x$kde[[i[1]]], vctrs::vec_slice(arg, i))
  })
  as.numeric(unlist(out))
}

#' @export
format.dist_kde <- function(x, ...) {
  kde_map(x, function(kde) {
    d <- NCOL(kde$x)
    if (d == 1) {
      return(sprintf("kde[1d, h=%.2g]", kde$h))
    }
    rows <- apply(kde$H, 1, function(u) toString(sprintf("%.2g", u)))
    sprintf("kde[%sd, H={%s}]", d, toString(paste0("(", rows, ")'")))
  })
}

#' @export
density.dist_kde <- function(x, at, ..., na.rm = TRUE) {
  kde_map_points(x, at, kde_density)
}

kde_density <- function(kde, at) {
  d <- NCOL(kde$x)
  if (d == 1) {
    den <- stats::approx(kde$eval.points, kde$estimate, xout = at)$y
  } else {
    # Turn at into a matrix
    if (is.list(at)) {
      at <- do.call(rbind, at)
    } else {
      at <- matrix(at, ncol = d)
    }
    # Bivariate interpolation
    if (d == 2L) {
      den <- bilinear_interpolation(
        x = kde$eval.points[[1]],
        y = kde$eval.points[[2]],
        z = kde$estimate,
        x0 = at[, 1],
        y0 = at[, 2]
      )
    } else {
      # Use nearest neighbours for d >= 3
      idx <- RANN::nn2(
        data = expand.grid(kde$eval.points),
        query = at,
        k = 1L
      )$nn.idx
      den <- as.vector(kde$estimate)[idx]
    }
  }
  # Separate genuine missing from unable to be computed
  den[is.na(den)] <- 0
  den[!stats::complete.cases(at)] <- NA
  return(den)
}

#' @exportS3Method distributional::log_density
log_density.dist_kde <- function(x, at, ..., na.rm = TRUE) {
  log(density.dist_kde(x, at = at, ..., na.rm = na.rm))
}

#' @exportS3Method distributional::cdf
cdf.dist_kde <- function(x, q, ..., tail = "lower", na.rm = TRUE) {
  p <- kde_map_points(x, q, function(kde, q) {
    # Apply independently over margins
    if (NCOL(kde$x) > 1) {
      stop("Multivariate kde cdf not implemented")
    }
    # Integrate density
    CDF <- cumintegral(kde$eval.points, kde$estimate)
    stats::approx(
      CDF$x,
      CDF$y,
      xout = q,
      yleft = 0,
      yright = 1,
      na.rm = na.rm
    )$y
  })
  if (tail == "upper") 1 - p else p
}

#' @export
quantile.dist_kde <- function(x, p, ..., tail = "lower", na.rm = TRUE) {
  if (tail == "upper") {
    p <- 1 - p
  }
  kde_map_points(x, p, function(kde, p) kde_quantile(kde, p, na.rm = na.rm))
}

kde_quantile <- function(kde, p, na.rm = TRUE) {
  if (NCOL(kde$x) > 1) {
    stop("Multivariate kde quantiles not implemented")
  }
  # Compute CDF at density ordinates
  CDF <- cumintegral(kde$eval.points, kde$estimate)
  stats::approx(
    CDF$y,
    CDF$x,
    xout = p,
    yleft = min(CDF$x),
    yright = max(CDF$x),
    ties = mean,
    na.rm = na.rm
  )$y
}

#' @exportS3Method distributional::generate
generate.dist_kde <- function(x, times, ...) {
  if (is_single_kde(x)) {
    kde_generate(x$kde, times)
  } else {
    unname(Map(kde_generate, x$kde, times))
  }
}

kde_generate <- function(kde, times) {
  d <- NCOL(kde$x)
  i <- sample(NROW(kde$x), size = times, replace = TRUE)
  if (d == 1) {
    kde$x[i] + stats::rnorm(times, sd = kde$h)
  } else {
    U <- chol(kde$H)
    kde$x[i, ] + matrix(stats::rnorm(d * times), nrow = times) %*% U
  }
}

#' @export
mean.dist_kde <- function(x, ...) {
  kde_map(
    x,
    function(kde) {
      if (NCOL(kde$x) > 1) {
        matrix(apply(kde$x, 2, mean, ...), ncol = NCOL(kde$x))
      } else {
        mean(kde$x, ...)
      }
    },
    combine = function(means) {
      if (is.matrix(means[[1]])) do.call(rbind, means) else unlist(means)
    }
  )
}

#' @exportS3Method stats::median
median.dist_kde <- function(x, na.rm = FALSE, ...) {
  quantile(x, 0.5, na.rm = na.rm, ...)
}

#' @exportS3Method distributional::covariance
covariance.dist_kde <- function(x, ...) {
  kde_map(
    x,
    function(kde) kde_covariance(kde, ...),
    combine = function(covariances) {
      if (is.matrix(covariances[[1]])) covariances else unlist(covariances)
    }
  )
}

kde_covariance <- function(kde, ...) {
  n <- NROW(kde$x)
  if (NCOL(kde$x) > 1) {
    (n - 1) / n * stats::cov(kde$x) + kde$H
  } else {
    (n - 1) / n * stats::var(kde$x, ...) + kde$h^2
  }
}

#' @exportS3Method distributional::skewness
skewness.dist_kde <- function(x, ..., na.rm = FALSE) {
  kde_map(x, function(kde) {
    if (NCOL(kde$x) > 1) {
      stop("Multivariate kde skewness is not yet implemented")
    }
    mean((kde$x - mean(kde$x))^3) / kde_covariance(kde)^1.5
  })
}

#' @exportS3Method distributional::kurtosis
# Excess kurtosis for consistency with distributional package
kurtosis.dist_kde <- function(x, ..., na.rm = FALSE) {
  kde_map(x, function(kde) {
    if (NCOL(kde$x) > 1) {
      stop("Multivariate kde kurtosis is not yet implemented")
    }
    h <- kde$h
    v <- kde_covariance(kde)
    (mean((kde$x - mean(kde$x))^4) + 6 * h^2 * v - 3 * h^4) / v^2 - 3
  })
}

# hdr.dist_kde is a modification of distributional:::hdr.dist_default,
# but uses the KDE at the data points to find falpha,
# rather than using the quantiles of the transformed distribution.
# This avoids the problem of having surprisal anomalies that are inconsistent with the HDR.

#' @exportS3Method distributional::hdr
hdr.dist_kde <- function(object, size, n = 4096, ...) {
  kde <- if (is_single_kde(object)) list(object$kde) else object$kde
  size <- vctrs::vec_recycle(size, length(kde))
  ends <- Map(function(kde, size) kde_hdr(kde, size, n), kde, size)
  distributional::new_hdr(
    lower = unname(lapply(ends, `[[`, "lower")),
    upper = unname(lapply(ends, `[[`, "upper")),
    size = size
  )
}

kde_hdr <- function(kde, size, n) {
  dist_y <- kde_density(kde, kde$x)
  falpha <- quantile(dist_y, probs = 1 - size / 100, type = 8)
  x <- kde_quantile(kde, seq(0.5 / n, 1 - 0.5 / n, length.out = n))
  y <- kde_density(kde, x)
  hdr <- crossing_alpha(falpha, x, y)
  lower_hdr <- seq_along(hdr) %% 2 == 1
  list(lower = hdr[lower_hdr], upper = hdr[!lower_hdr])
}

crossing_alpha <- function(alpha, x, y) {
  it <- seq_len(length(y) - 1)
  dd <- y - alpha
  dd <- dd[it + 1] * dd[it]
  index <- it[dd <= 0]
  out <- unique(vapply(
    index,
    function(.x) {
      stats::approx(
        y[.x + c(0, 1)],
        x[.x + c(0, 1)],
        xout = alpha
      )$y
    },
    numeric(1L)
  ))
  c(x[1][y[1] > alpha], out, x[length(x)][y[length(y)] > alpha])
}

#' @exportS3Method distributional::parameters
parameters.dist_kde <- function(x, ...) {
  if (is_single_kde(x)) {
    if (NCOL(x$kde$x) > 1) list(H = x$kde$H) else list(h = x$kde$h)
  } else if (NCOL(x$kde[[1]]$x) > 1) {
    vctrs::new_data_frame(list(H = lapply(x$kde, `[[`, "H")))
  } else {
    vctrs::new_data_frame(list(h = kde_map(x, function(kde) kde$h)))
  }
}

# Trapezoidal integration of y(x) over x
# Assumes x is ordered and x and y are the same length
# Returns cumulative integral over a grid
cumintegral <- function(x, y, grid = TRUE) {
  n <- length(x)
  if (n == 1) {
    return(list(x = x, y = 0))
  }
  if (grid) {
    # Set up fine grid
    xgrid <- seq(x[1], x[n], l = 1001)
    ygrid <- stats::approx(x, y, xout = xgrid)$y
  } else {
    xgrid <- x
    ygrid <- y
  }
  # Apply trapezoidal rule
  cell <- 0.5 * (ygrid[1:1000] + ygrid[2:1001]) * (xgrid[2] - xgrid[1])
  list(x = xgrid, y = cumsum(c(0, cell)))
}
