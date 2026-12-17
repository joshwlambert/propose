#' Convert the parameters of a probability distribution to summary statistics
#'
#' @description
#' Calculate the summary statistics of a Lognormal (`convert_params_lnorm()`),
#' Gamma (`convert_params_gamma()`) or Weibull (`convert_params_weibull()`)
#' distribution from its parameters.
#'
#' @details
#' Code adapted from the \pkg{epiparameter} R package (MIT licenced).
#'
#' @param meanlog A `numeric` scalar: the mean of the Lognormal distribution
#'   on the log scale.
#' @param sdlog A non-negative `numeric` scalar: the standard deviation of the
#'   Lognormal distribution on the log scale.
#' @param shape A non-negative `numeric` scalar: the shape of the Gamma or
#'   Weibull distribution.
#' @param scale A non-negative `numeric` scalar: the scale of the Gamma or
#'   Weibull distribution.
#'
#' @return A named `list` with elements `mean` and `sd`, the mean and standard
#'   deviation of the distribution (the only summary statistics ***propose***
#'   uses).
#' @name convert_params
#' @keywords internal
NULL

assert_non_neg_number <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 0) {
    stop("`", name, "` must be a single non-negative number", call. = FALSE)
  }
  invisible(x)
}

#' @rdname convert_params
convert_params_lnorm <- function(meanlog, sdlog) {
  assert_non_neg_number(sdlog, "sdlog")
  mean <- exp(meanlog + sdlog^2 / 2)
  var <- (exp(sdlog^2) - 1) * exp(2 * meanlog + sdlog^2)
  list(mean = mean, sd = sqrt(var))
}

#' @rdname convert_params
convert_params_gamma <- function(shape, scale) {
  assert_non_neg_number(shape, "shape")
  assert_non_neg_number(scale, "scale")
  mean <- shape * scale
  var <- shape * scale^2
  list(mean = mean, sd = sqrt(var))
}

#' @rdname convert_params
convert_params_weibull <- function(shape, scale) {
  assert_non_neg_number(shape, "shape")
  assert_non_neg_number(scale, "scale")
  mean <- scale * gamma(1 + 1 / shape)
  var <- scale^2 * (gamma(1 + 2 / shape) - (gamma(1 + 1 / shape))^2)
  list(mean = mean, sd = sqrt(var))
}
