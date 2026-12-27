# Changelog

## weird (development version)

- [`dist_kde()`](https://pkg.robjhyndman.com/weird/reference/dist_kde.md)
  and the functions that use distributional objects now work with the
  development version of distributional, where methods are applied to a
  vector of distributions at once.
- [`fetch_chewing_gum()`](https://pkg.robjhyndman.com/weird/reference/fetch_chewing_gum.md)
  downloads images of chewing gum with and without defects, from the
  VisA data set.
- [`fetch_fashion_dinov2()`](https://pkg.robjhyndman.com/weird/reference/fetch_fashion_dinov2.md)
  downloads DINOv2 embeddings of the Fashion-MNIST test images.
- [`fetch_fashion_mnist()`](https://pkg.robjhyndman.com/weird/reference/fetch_fashion_mnist.md)
  downloads the 10,000 images in the Fashion-MNIST test set.
- [`gg_hdrboxplot()`](https://pkg.robjhyndman.com/weird/reference/gg_hdrboxplot.md)
  gains a `distribution` argument, allowing the HDRs to be computed from
  a specified distribution rather than a kernel density estimate of the
  data.

## weird 3.2.0

CRAN release: 2026-11-20

### Breaking changes

- [`glosh_scores()`](https://pkg.robjhyndman.com/weird/reference/glosh_scores.md)
  and
  [`lof_scores()`](https://pkg.robjhyndman.com/weird/reference/lof_scores.md)
  now use the `k` nearest neighbours excluding the observation itself.
  Previously the observation itself was also included, so scores will
  differ from earlier versions.
- [`lof_scores()`](https://pkg.robjhyndman.com/weird/reference/lof_scores.md)
  no longer replaces infinite values by 1.

### New features

- New data sets: `fashion` (Fashion-MNIST sneakers with planted images
  of other classes), `road_deaths` (every road crash death in Australia
  from 1989 to 2025), `us_mortality` (US weekly deaths and death rates,
  2015–2025), and `us_senate_edges` and `us_senate_members` (US Senate
  co-voting networks from the 40th to the 113th Congress, with the name,
  state, party and ICPSR identifier of each senator).
- [`fetch_oz_books()`](https://pkg.robjhyndman.com/weird/reference/fetch_oz_books.md)
  downloads the text of 29 Oz books by L. Frank Baum and Ruth Plumly
  Thompson.
- [`fetch_pets2006()`](https://pkg.robjhyndman.com/weird/reference/fetch_pets2006.md)
  downloads frames from the PETS2006 video.
- [`surprisals()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  and
  [`surprisals_prob()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  now have methods for factors, giving the surprisals and exact
  surprisal probabilities of categorical data. The category
  probabilities are estimated from the data (optionally with a Dirichlet
  `prior` added to each count, and with `loo = TRUE` for leave-one-out
  estimates), or supplied with `prob`.

### Minor improvements and bug fixes

- `kde_bandwidth(method = "lookout")` no longer crashes R when the data
  contain points that differ only by floating-point error (e.g. PCA
  scores of identical observations);
  [`mlpack::emst()`](https://rdrr.io/pkg/mlpack/man/emst.html) could
  overflow the C stack on such near-duplicates.
- [`surprisals()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  and
  [`surprisals_prob()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  are much faster for Gaussian mixtures (e.g. from
  [`dist_mclust()`](https://pkg.robjhyndman.com/weird/reference/dist_mclust.md)),
  which are now evaluated directly rather than one observation at a
  time. They also give finite surprisals for observations far into the
  tails, where the mixture density previously underflowed to zero.
- [`surprisals_prob()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  now fits the GPD approximation to rescaled excesses, so the optimiser
  converges when the surprisals above the threshold are large.
  Previously the fit could stop at the iteration limit, giving
  inaccurate tail probabilities. A warning is now given if the fit does
  not converge.

## weird 3.1.0

CRAN release: 2026-09-07

- [`dist_kde()`](https://pkg.robjhyndman.com/weird/reference/dist_kde.md)
  HDR calculations now always use the density at the data points
  (previously this required at least 200 observations), following
  `hdrcde`.
- `dist_density()` removed in favour of
  [`distributional::dist_density()`](https://pkg.mitchelloharawild.com/distributional/reference/dist_density.html).
- [`gg_density()`](https://pkg.robjhyndman.com/weird/reference/gg_density.md)
  now labels the axis with the variable name when plotting a `dist_kde`
  object, if available.
- [`hdr_regions()`](https://pkg.robjhyndman.com/weird/reference/hdr_regions.md)
  added, showing which highest density region each observation falls in,
  for one or more coverage probabilities, from a univariate or bivariate
  `dist_kde` object.
- [`kde_bandwidth()`](https://pkg.robjhyndman.com/weird/reference/kde_bandwidth.md)
  gains `method = "scv"`, a smoothed cross-validation bandwidth
  estimator using
  [`ks::hscv()`](https://mvstat.net/ks/reference/Hscv.html)/[`ks::Hscv()`](https://mvstat.net/ks/reference/Hscv.html).
- [`hampel_anomalies()`](https://pkg.robjhyndman.com/weird/reference/hampel_anomalies.md)
  gains `alpha` and `approximation` arguments, allowing anomalies to be
  declared using a significance level rather than a fixed number of
  standard deviations.

## weird 3.0.0

CRAN release: 2026-07-06

- Moved the Old Faithful Geyser examples from the README into a new
  vignette,
  [`vignette("old-faithful")`](https://pkg.robjhyndman.com/weird/articles/old-faithful.md).
- [`augment()`](https://generics.r-lib.org/reference/augment.html)
  method added for rrcov `Pca*` objects, returning the principal
  component scores, score distances and orthogonal distances, optionally
  alongside the original data.
- [`dist_mclust()`](https://pkg.robjhyndman.com/weird/reference/dist_mclust.md)
  added to convert a Gaussian mixture model (`Mclust` object) to a
  distributional object.
- [`density_df()`](https://pkg.robjhyndman.com/weird/reference/density_df.md)
  added, converting a distributional object to a data frame containing
  density values over a grid, suitable for plotting.
- [`biplot_projection()`](https://pkg.robjhyndman.com/weird/reference/biplot_projection.md)
  added, drawing a two-dimensional projection of scores with the
  original variable axes overlaid as arrows.
- [`outlier_map()`](https://pkg.robjhyndman.com/weird/reference/outlier_map.md)
  added, drawing the score distance against the orthogonal distance for
  a `prcomp` or rrcov `Pca*` object, with optional cutoff thresholds
  classifying observations as regular, good leverage points, orthogonal
  outliers or bad leverage points.
- Added
  [`fetch_air_quality()`](https://pkg.robjhyndman.com/weird/reference/fetch_air_quality.md)
  to download Beijing air quality data from 12 monitoring stations
  (2013-2017).
- Added `gun_deaths` dataset containing firearm homicide rates and gun
  ownership by country for 2017.
- `wine_reviews` columns have been reordered.
- `gg_density_layer()` removed,
- [`lof_scores()`](https://pkg.robjhyndman.com/weird/reference/lof_scores.md)
  now returns 1 (instead of 0) when there are too many duplicates.
- [`mvscale()`](https://pkg.robjhyndman.com/weird/reference/mvscale.md)
  now better handles missing and infinite values, and returns centering
  and scaling terms as attributes.
- [`dist_kde()`](https://pkg.robjhyndman.com/weird/reference/dist_kde.md)
  is now robust to missing values.
- Removed several dependencies
- Bug fixes and documentation improvements

## weird 2.1.0

CRAN release: 2026-05-05

- Added
  [`surprisals()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  and
  [`surprisals_prob()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  for `glm` objects
- Faster calculation of
  [`surprisals_prob()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  for `lm` and `gam` objects
- More accurate rank-based surprisal calculation when ties and missings
  present
- More accurate HDR calculations
- Added covariance calculation for multivariate `dist_kde` objects
- Added
  [`distributional::hdr()`](https://pkg.mitchelloharawild.com/distributional/reference/hdr.html)
  and
  [`distributional::parameters()`](https://pkg.mitchelloharawild.com/distributional/reference/parameters.html)
  methods for `dist_kde` objects
- Faster calculation for
  [`kde_bandwidth()`](https://pkg.robjhyndman.com/weird/reference/kde_bandwidth.md)
  with `method = "lookout"`, now using [mlpack](https://www.mlpack.org/)
  for merge distances
- [`mvscale()`](https://pkg.robjhyndman.com/weird/reference/mvscale.md)
  re-added to [weird](https://pkg.robjhyndman.com/weird/)
- Dropped [lookout](https://sevvandi.github.io/lookout/) package
  dependency
- Added lots of unit tests
- Better docs
- Bug fixes

## weird 2.0.0

CRAN release: 2026-01-27

- Added `fr_mortality` data set
- Updated `oldfaithful` and `cricket_batting` data sets
- Refactored package to use
  [distributional](https://pkg.robjhyndman.com/distributional/) objects
- Added
  [`dist_kde()`](https://pkg.robjhyndman.com/weird/reference/dist_kde.md)
  and `dist_density()`
- Removed `as_kde()` and `autoplot.kde()`
- Rewrote
  [`kde_bandwidth()`](https://pkg.robjhyndman.com/weird/reference/kde_bandwidth.md)
  to handle more methods
- Added
  [`gg_density()`](https://pkg.robjhyndman.com/weird/reference/gg_density.md)
  and `gg_density_layer()`
- Replaced `density_scores()` with
  [`surprisals()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  and added
  [`surprisals_prob()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
- Updated
  [`gg_bagplot()`](https://pkg.robjhyndman.com/weird/reference/bagplot.md)
  and
  [`gg_hdrboxplot()`](https://pkg.robjhyndman.com/weird/reference/gg_hdrboxplot.md)
  to use `show_points` argument
- Removed `lookout()`
- Added
  [`hampel_anomalies()`](https://pkg.robjhyndman.com/weird/reference/hampel_anomalies.md)
- [`mvscale()`](https://pkg.robjhyndman.com/weird/reference/mvscale.md)
  moved to [lookout](https://sevvandi.github.io/lookout/) package
- Dropped `interpolation` dependency
- No longer exporting `weird_packages()` and `weird_conflicts()`

## weird 1.0.2

CRAN release: 2024-01-24

- Removed `wine_reviews` dataset and created
  [`fetch_wine_reviews()`](https://pkg.robjhyndman.com/weird/reference/fetch_wine_reviews.md)
  function.
- Bug fixes.

## weird 1.0.0

CRAN release: 2024-01-12

- Initial CRAN submission.
