# Package index

## Package

- [`weird`](https://pkg.robjhyndman.com/weird/reference/weird-package.md)
  [`weird-package`](https://pkg.robjhyndman.com/weird/reference/weird-package.md)
  : weird: Functions and Data Sets for "That's Weird: Anomaly Detection
  Using R" by Rob J Hyndman

## Data

Data sets included in the package

- [`n01`](https://pkg.robjhyndman.com/weird/reference/n01.md) :
  Multivariate standard normal data
- [`cricket_batting`](https://pkg.robjhyndman.com/weird/reference/cricket_batting.md)
  : Cricket batting data for international test players
- [`gun_deaths`](https://pkg.robjhyndman.com/weird/reference/gun_deaths.md)
  : Gun ownership and homicide rates by country
- [`oldfaithful`](https://pkg.robjhyndman.com/weird/reference/oldfaithful.md)
  : Old faithful eruption data
- [`fr_mortality`](https://pkg.robjhyndman.com/weird/reference/fr_mortality.md)
  : French mortality rates by age and sex
- [`us_mortality`](https://pkg.robjhyndman.com/weird/reference/us_mortality.md)
  : US weekly mortality
- [`fashion`](https://pkg.robjhyndman.com/weird/reference/fashion.md) :
  Fashion-MNIST sneakers
- [`us_senate_edges`](https://pkg.robjhyndman.com/weird/reference/us_senate.md)
  [`us_senate_members`](https://pkg.robjhyndman.com/weird/reference/us_senate.md)
  : US Senate co-voting networks
- [`road_deaths`](https://pkg.robjhyndman.com/weird/reference/road_deaths.md)
  : Australian road deaths
- [`fetch_air_quality()`](https://pkg.robjhyndman.com/weird/reference/fetch_air_quality.md)
  : Air quality data for 12 Beijing monitoring stations from 2013 to
  2017
- [`fetch_chewing_gum()`](https://pkg.robjhyndman.com/weird/reference/fetch_chewing_gum.md)
  : Chewing gum images with defects
- [`fetch_fashion_dinov2()`](https://pkg.robjhyndman.com/weird/reference/fetch_fashion_dinov2.md)
  : DINOv2 embeddings of the Fashion-MNIST test images
- [`fetch_fashion_mnist()`](https://pkg.robjhyndman.com/weird/reference/fetch_fashion_mnist.md)
  : Fashion-MNIST test images
- [`fetch_oz_books()`](https://pkg.robjhyndman.com/weird/reference/fetch_oz_books.md)
  : Oz books by L. Frank Baum and Ruth Plumly Thompson
- [`fetch_pets2006()`](https://pkg.robjhyndman.com/weird/reference/fetch_pets2006.md)
  : PETS2006 video frames
- [`fetch_wine_reviews()`](https://pkg.robjhyndman.com/weird/reference/fetch_wine_reviews.md)
  : Wine prices and points

## Functions for scaling data

- [`mvscale()`](https://pkg.robjhyndman.com/weird/reference/mvscale.md)
  : Compute robust multivariate scaled data

## Functions for calculating anomaly scores

- [`glosh_scores()`](https://pkg.robjhyndman.com/weird/reference/glosh_scores.md)
  : GLOSH scores
- [`lof_scores()`](https://pkg.robjhyndman.com/weird/reference/lof_scores.md)
  : Local outlier factors
- [`stray_scores()`](https://pkg.robjhyndman.com/weird/reference/stray_scores.md)
  : Stray scores
- [`surprisals()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  [`surprisals_prob()`](https://pkg.robjhyndman.com/weird/reference/surprisals.md)
  : Surprisals and surprisal probabilities
- [`surprisals(`*`<lm>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_model.md)
  [`surprisals(`*`<glm>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_model.md)
  [`surprisals(`*`<gam>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_model.md)
  [`surprisals_prob(`*`<lm>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_model.md)
  [`surprisals_prob(`*`<glm>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_model.md)
  [`surprisals_prob(`*`<gam>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_model.md)
  : Surprisals and surprisal probabilities computed from a model
- [`surprisals(`*`<numeric>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_data.md)
  [`surprisals(`*`<matrix>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_data.md)
  [`surprisals(`*`<data.frame>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_data.md)
  [`surprisals_prob(`*`<numeric>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_data.md)
  [`surprisals_prob(`*`<matrix>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_data.md)
  [`surprisals_prob(`*`<data.frame>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_data.md)
  : Surprisals and surprisal probabilities computed from data
- [`surprisals(`*`<factor>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_factor.md)
  [`surprisals_prob(`*`<factor>`*`)`](https://pkg.robjhyndman.com/weird/reference/surprisals_factor.md)
  : Surprisals and surprisal probabilities of categorical data

## Functions for identifying anomalies

- [`peirce_anomalies()`](https://pkg.robjhyndman.com/weird/reference/peirce_anomalies.md)
  [`chauvenet_anomalies()`](https://pkg.robjhyndman.com/weird/reference/peirce_anomalies.md)
  : Anomalies according to Peirce's and Chauvenet's criteria
- [`grubbs_anomalies()`](https://pkg.robjhyndman.com/weird/reference/grubbs_anomalies.md)
  [`dixon_anomalies()`](https://pkg.robjhyndman.com/weird/reference/grubbs_anomalies.md)
  : Statistical tests for anomalies using Grubbs' test and Dixon's test
- [`hampel_anomalies()`](https://pkg.robjhyndman.com/weird/reference/hampel_anomalies.md)
  : Identify anomalies using the Hampel filter
- [`stray_anomalies()`](https://pkg.robjhyndman.com/weird/reference/stray_anomalies.md)
  : Stray anomalies

## Functions for working with kernel density estimates

- [`dist_kde()`](https://pkg.robjhyndman.com/weird/reference/dist_kde.md)
  : Create distributional object based on a kernel density estimate
- [`kde_bandwidth()`](https://pkg.robjhyndman.com/weird/reference/kde_bandwidth.md)
  : Robust bandwidth estimation for kernel density estimation

## Functions for distributions

- [`dist_mclust()`](https://pkg.robjhyndman.com/weird/reference/dist_mclust.md)
  : Convert Gaussian mixture model to a distributional object
- [`hdr_table()`](https://pkg.robjhyndman.com/weird/reference/hdr_table.md)
  : Table of Highest Density Regions
- [`hdr_regions()`](https://pkg.robjhyndman.com/weird/reference/hdr_regions.md)
  : Highest density regions for each observation
- [`density_df()`](https://pkg.robjhyndman.com/weird/reference/density_df.md)
  : Convert distributional object to a data frame

## Functions for producing plots

- [`biplot_projection()`](https://pkg.robjhyndman.com/weird/reference/biplot_projection.md)
  : Biplot of a two-dimensional projection
- [`gg_density()`](https://pkg.robjhyndman.com/weird/reference/gg_density.md)
  : Produce ggplot of densities from distributional objects in 1 or 2
  dimensions
- [`outlier_map()`](https://pkg.robjhyndman.com/weird/reference/outlier_map.md)
  : Outlier map from a projection or principal component analysis
- [`gg_bagplot()`](https://pkg.robjhyndman.com/weird/reference/bagplot.md)
  : Bagplot
- [`gg_hdrboxplot()`](https://pkg.robjhyndman.com/weird/reference/gg_hdrboxplot.md)
  : HDR plot

## Functions for working with principal component analyses

- [`augment(`*`<Pca>`*`)`](https://pkg.robjhyndman.com/weird/reference/augment.Pca.md)
  : Augment data with results from a robust principal component analysis
