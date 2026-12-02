# Describe the same complete cases used in the model, on their original scale.
descriptive_statistics <- function(x, reliability = NULL) {
  n <- nrow(x)
  sd <- apply(x, 2L, stats::sd)
  z <- sweep(sweep(x, 2L, colMeans(x)), 2L, ifelse(sd > 0, sd, NA_real_), "/")
  skewness <- n * colSums(z^3) / ((n - 1) * (n - 2))
  kurtosis <- n * (n + 1) * colSums(z^4) / ((n - 1) * (n - 2) * (n - 3)) -
    3 * (n - 1)^2 / ((n - 2) * (n - 3))

  # Undefined correlations for constant composite scores remain missing.
  correlations <- crossprod(z) / (n - 1)
  correlations[] <- pmax(-1, pmin(1, correlations))
  p <- 2 * stats::pt(-abs(correlations) * sqrt((n - 2) / (1 - correlations^2)), n - 2)
  skew_se <- sqrt(6 * n * (n - 1) / ((n - 2) * (n + 1) * (n + 3)))
  kurtosis_se <- sqrt(4 * (n^2 - 1) * skew_se^2 / ((n - 3) * (n + 5)))
  list(stats = data.frame(Variable = colnames(x), Mean = colMeans(x), SD = sd,
                          Skewness = skewness, Kurtosis = kurtosis, row.names = NULL),
       alpha = reliability, correlation = correlations, p = p,
       skew_se = skew_se, kurtosis_se = kurtosis_se)
}

latent_descriptives <- function(x, measures, covariates) {
  composites <- lapply(measures, function(items) rowMeans(x[, items, drop = FALSE]))
  reliability <- vapply(measures, function(items) {
    indicators <- x[, items, drop = FALSE]
    k <- length(items)
    total_variance <- stats::var(rowSums(indicators))
    if (!is.finite(total_variance) || total_variance <= 0) return(NA_real_)
    k / (k - 1) * (1 - sum(apply(indicators, 2L, stats::var)) / total_variance)
  }, numeric(1))
  scores <- cbind(do.call(cbind, composites), x[, covariates, drop = FALSE])
  descriptive_statistics(scores, reliability[colnames(scores)])
}
