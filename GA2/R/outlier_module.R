# GA2 Module 3: Advanced Outlier Detection
# Methods are variable- and model-dependent; flagged values require context,
# not automatic deletion.

detect_univariate_outliers <- function(x) {
  x <- as.numeric(x)
  valid <- is.finite(x)
  values <- x[valid]
  if (length(values) < 4L) stop("At least four finite observations are required.")

  z <- rep(NA_real_, length(x))
  s <- stats::sd(values)
  if (is.finite(s) && s > 0) z[valid] <- (values - mean(values)) / s

  q <- stats::quantile(values, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
  iqr_value <- q[2] - q[1]
  lower <- q[1] - 1.5 * iqr_value
  upper <- q[2] + 1.5 * iqr_value

  data.frame(
    value = x,
    z_score = z,
    flag_z = !is.na(z) & abs(z) > 3,
    flag_iqr = valid & (x < lower | x > upper)
  )
}

detect_multivariate_outliers <- function(data, variables, alpha = 0.001) {
  x <- data[, variables, drop = FALSE]
  if (!all(vapply(x, is.numeric, logical(1)))) {
    stop("All selected Mahalanobis variables must be numeric.")
  }

  complete <- stats::complete.cases(x)
  x_complete <- x[complete, , drop = FALSE]
  if (nrow(x_complete) <= ncol(x_complete) + 1L) {
    stop("Not enough complete observations for Mahalanobis distance.")
  }

  center <- colMeans(x_complete)
  covariance <- stats::cov(x_complete)
  if (qr(covariance)$rank < ncol(covariance)) {
    stop("Covariance matrix is singular; review variables before Mahalanobis analysis.")
  }

  d2 <- rep(NA_real_, nrow(data))
  d2[complete] <- stats:: mahalanobis(x_complete, center, covariance)
  cutoff <- stats::qchisq(1 - alpha, df = ncol(x_complete))

  data.frame(
    mahalanobis_d2 = d2,
    cutoff = cutoff,
    flag_mahalanobis = !is.na(d2) & d2 > cutoff
  )
}

detect_influence <- function(model) {
  if (!inherits(model, "lm") && !inherits(model, "glm")) {
    stop("Provide a fitted lm or glm model.")
  }

  cooks <- stats::cooks.distance(model)
  threshold <- 4 / length(cooks)
  data.frame(
    observation = seq_along(cooks),
    cooks_distance = as.numeric(cooks),
    threshold = threshold,
    influential = is.finite(cooks) & cooks > threshold
  )
}
