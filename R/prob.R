#' Beta Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_beta(c(0, 0.5, 1), 2, 3)
prob_beta <- function(x, alpha = 1, beta = 1) {
  stats::pbeta(q = x, shape1 = alpha, shape2 = beta)
}

#' Exponential Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#' @param mean A non-negative numeric vector of means, as an alternative to
#'   `rate`.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_exp(c(0, 1, 2), 2)
#' prob_exp(c(0, 1, 2), mean = 0.5)
prob_exp <- function(x, rate = 1, mean = NULL) {
  rate <- exp_rate(rate, mean, missing(rate))
  stats::pexp(q = x, rate = rate)
}

#' Beta-Binomial Cumulative Distribution Function
#'
#' This parameterization of the beta-binomial distribution uses an expected
#' probability parameter, `prob`, and a dispersion parameter, `theta`. The
#' parameters of the underlying beta mixture are `alpha = (2 * prob) / theta`
#' and `beta = (2 * (1 - prob)) / theta`. This parameterization of `theta` is
#' unconventional, but has useful properties when modelling. When `theta = 0`,
#' the beta-binomial reverts to the binomial distribution. When `theta = 1` and
#' `prob = 0.5`, the parameters of the beta distribution become `alpha = 1` and
#' `beta = 1`, which correspond to a uniform distribution for the beta-binomial
#' probability parameter.
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examplesIf rlang::is_installed("extraDistr")
#' prob_beta_binom(c(0, 1, 2), 3, 0.5, 0)
prob_beta_binom <- function(x, size = 1, prob = 0.5, theta = 0) {
  rlang::check_installed("extraDistr")
  alpha <- prob * 2 * (1 / theta)
  beta <- (1 - prob) * 2 * (1 / theta)
  if (!is.na(theta) & theta == 0) {
    return(prob_binom(x = x, size = size, prob = prob))
  }
  extraDistr::pbbinom(q = x, size = size, alpha = alpha, beta = beta)
}


#' Bernoulli Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_bern(c(TRUE, FALSE), 0.7)
prob_bern <- function(x, prob = 0.5) {
  prob_binom(x, size = 1, prob = prob)
}

#' Binomial Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_binom(c(0, 1, 2), 2, 0.3)
prob_binom <- function(x, size = 1, prob = 0.5) {
  stats::pbinom(q = x, size = size, prob = prob)
}

#' Gamma Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_gamma(c(0, 1, 2), 1, 2)
prob_gamma <- function(x, shape = 1, rate = 1) {
  stats::pgamma(q = x, shape = shape, rate = rate)
}

#' Gamma-Poisson Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_gamma_pois(c(0, 1, 2), 1, 1)
prob_gamma_pois <- function(x, lambda = 1, theta = 0) {
  prob_neg_binom(x, lambda = lambda, theta = theta)
}

#' Zero-Inflated Gamma-Poisson Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_gamma_pois_zi(c(1, 3, 4), 3, 1, prob = 0.5)
prob_gamma_pois_zi <- function(x, lambda = 1, theta = 0, prob = 0) {
  prob *
    (x >= 0) +
    (1 - prob) * stats::pnbinom(q = x, mu = lambda, size = 1 / theta)
}

#' Log-Normal Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_lnorm(10, 0, 2)
prob_lnorm <- function(x, meanlog = 0, sdlog = 1) {
  stats::plnorm(q = x, meanlog = meanlog, sdlog = sdlog)
}

#' Negative Binomial Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_neg_binom(c(0, 1, 2), 2, 1)
prob_neg_binom <- function(x, lambda = 1, theta = 0) {
  stats::pnbinom(q = x, mu = lambda, size = 1 / theta)
}

#' Normal Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_norm(c(-2:2))
prob_norm <- function(x, mean = 0, sd = 1) {
  stats::pnorm(q = x, mean = mean, sd = sd)
}

#' Poisson Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_pois(c(1, 3, 4), 3)
prob_pois <- function(x, lambda = 1) {
  stats::ppois(q = x, lambda = lambda)
}

#' Zero-Inflated Poisson Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_pois_zi(c(1, 3, 4), 3, prob = 0.5)
prob_pois_zi <- function(x, lambda = 1, prob = 0) {
  prob * (x >= 0) + (1 - prob) * stats::ppois(q = x, lambda = lambda)
}

#' Skew Normal Cumulative Distribution Function
#'
#' @inheritParams dskewnorm
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examplesIf rlang::is_installed("sn")
#' prob_skewnorm(c(-2:2))
#' prob_skewnorm(c(-2:2), shape = -2)
#' prob_skewnorm(c(-2:2), shape = 2)
prob_skewnorm <- function(x, location = 0, scale = 1, shape = 0, ...,
                          mean, sd) {
  if (!missing(mean)) {
    lifecycle::deprecate_warn(when = "0.10.1", what = "prob_skewnorm(mean)",
                              id = "prob_skewnorm location",
                              with = "prob_skewnorm(location)")
    location <- mean
  }
  if (!missing(sd)) {
    lifecycle::deprecate_warn(when = "0.10.1", what = "prob_skewnorm(sd)",
                              id = "prob_skewnorm scale",
                              with = "prob_skewnorm(scale)")
    scale <- sd
  }
  chk_unused(...)
  pskewnorm(q = x, location = location, scale = scale, shape = shape)
}

#' Skew-Lognormal Cumulative Distribution Function
#'
#' @inheritParams dskewlnorm
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examplesIf rlang::is_installed("sn")
#' prob_skewlnorm(1:5)
#' prob_skewlnorm(1:5, shapelog = -2)
#' prob_skewlnorm(1:5, shapelog = 2)
prob_skewlnorm <- function(x, locationlog = 0, scalelog = 1, shapelog = 0,
                           ..., meanlog, sdlog, shape) {
  if (!missing(meanlog)) {
    lifecycle::deprecate_warn(when = "0.10.1", what = "prob_skewlnorm(meanlog)",
                              id = "prob_skewlnorm locationlog",
                              with = "prob_skewlnorm(locationlog)")
    locationlog <- meanlog
  }
  if (!missing(sdlog)) {
    lifecycle::deprecate_warn(when = "0.10.1", what = "prob_skewlnorm(sdlog)",
                              id = "prob_skewlnorm scalelog",
                              with = "prob_skewlnorm(scalelog)")
    scalelog <- sdlog
  }
  if (!missing(shape)) {
    lifecycle::deprecate_warn(when = "0.10.1", what = "prob_skewlnorm(shape)",
                              id = "prob_skewlnorm shapelog",
                              with = "prob_skewlnorm(shapelog)")
    shapelog <- shape
  }
  chk_unused(...)
  pskewlnorm(q = x, locationlog = locationlog, scalelog = scalelog,
             shapelog = shapelog)
}

#' Student's t Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_student(c(1, 3.5, 4), mean = 1, sd = 2, theta = 1 / 3)
prob_student <- function(x, mean = 0, sd = 1, theta = 0) {
  chk::chk_gte(sd, 0)
  df <- 1 / theta
  stats::pt((x - mean) / sd, df)
}

#' Uniform Cumulative Distribution Function
#'
#' @inheritParams params
#' @param x A numeric vector of quantiles.
#'
#' @return An numeric vector of the corresponding probabilities.
#' @family prob_dist
#' @export
#'
#' @examples
#' prob_unif(c(0, 0.5, 1))
prob_unif <- function(x, min = 0, max = 1) {
  stats::punif(q = x, min = min, max = max)
}
