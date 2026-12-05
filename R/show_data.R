# Function to construct a data frame for plotting purposes
# The object is a distributional object returned from dist_kde(), in which case
# the observations are taken from the object. Otherwise, `data` must supply
# the observations (a vector or matrix) for a single distribution.

show_data <- function(
  object,
  prob,
  threshold,
  anomalies = FALSE,
  den_at_data = NULL,
  data = NULL
) {
  # Names of distributions
  dist_names <- names_dist(object)
  d <- dimension_dist(object)

  # Extract data
  if (is.null(data)) {
    x <- lapply(vctrs::vec_data(object), function(u) u$kde$x)
  } else {
    x <- list(as.matrix(data))
  }
  names(x) <- dist_names
  if (all(lengths(x) == 0)) {
    stop("No observations found")
  }
  # Drop distributions with no data
  some_data <- which(lengths(x) > 0)
  object <- object[some_data]
  x <- x[some_data]
  show_x <- Map(
    function(u, dist) {
      tmp <- dplyr::as_tibble(u) |> dplyr::mutate(distribution = dist)
      d <- NCOL(u)
      colnames(tmp)[seq(d)] <- c("x", "y")[seq(d)]
      return(tmp)
    },
    x,
    names(x)
  )
  # Compute density values, reusing a precomputed vector when the caller
  # (gg_hdrboxplot(), for its single KDE distribution) already has it.
  if (!is.null(den_at_data) && length(object) == 1L) {
    show_x[[1]]$den <- den_at_data
  } else {
    show_x <- mapply(
      function(u, dist) {
        d <- NCOL(u) - 1
        u$den <- unlist(density(dist, at = as.matrix(u[, seq(d)])))
        return(u)
      },
      u = show_x,
      dist = as.list(object),
      SIMPLIFY = FALSE
    )
  }
  # Compute surprisal probabilities
  if (anomalies) {
    show_x <- mapply(
      function(u, dist) {
        d <- NCOL(u) - 2
        data <- as.matrix(u[, seq(d)])
        s <- surprisals_from_den(
          data,
          den = log(u$den),
          distribution = dist,
          loo = TRUE
        )
        u$prob <- surprisal_prob_from_s(
          s,
          distribution = dist,
          approximation = "gpd",
          threshold_probability = 0.10
        )
        return(u)
      },
      u = show_x,
      dist = as.list(object),
      SIMPLIFY = FALSE
    )
  }
  # Divide into HDR groups
  if (!is.null(threshold)) {
    show_x <- mapply(
      function(u, threshold) {
        u$group <- cut(
          u$den,
          breaks = c(0, threshold$threshold, Inf),
          labels = FALSE
        )
        u$group <- factor(
          u$group,
          levels = rev(seq(length(prob) + 1)),
          labels = c(paste0(sort(prob) * 100, "%"), "Outside")
        )
        u$level <- sort(threshold$level)[as.numeric(u$group)]
        u$level[is.na(u$level)] <- Inf
        return(u)
      },
      u = show_x,
      threshold = split(threshold, threshold$distribution),
      SIMPLIFY = FALSE
    )
  }
  # Mark anomalies
  if (anomalies) {
    # Anomalies are points with p < 0.005
    show_x <- lapply(
      show_x,
      function(u) {
        u$anomaly <- u$prob < 0.005 & u$group == "Outside"
        return(u)
      }
    )
  }
  # Combine into a single tibble
  do.call(rbind, show_x)
}
