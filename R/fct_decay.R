# =============================================================================
# fct_decay.R -- distance-decay closed-form helpers
# =============================================================================
#
# Purpose : Convert a fitted decay parameter into two interpretable quantities
#           used throughout Step 4 and the OSM decay appendix: the half-life
#           (travel time at which relative weight falls to 0.5) and the relative
#           weight w(t) at an arbitrary travel time. Both dispatch on the three
#           functional forms the paper compares (exponential, power, Gaussian).
#
# Paper   : Lee (2026), Section on opportunity-adjusted decay (RQ3); OSM App. H.
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

#' Half-life of a decay function, in minutes.
#'
#' The travel time t at which the relative weight equals 0.5, solved in closed
#' form for each form: exponential ln(2)/lambda; power 2^(1/alpha) - 1;
#' Gaussian sqrt(ln(2)/beta).
#'
#' @param model_name One of "exponential", "power", "gaussian".
#' @param decay_parameter The fitted rate/exponent (> 0).
#' @return Half-life in minutes, or NA for a non-positive parameter/unknown form.
decay_half_life <- function(model_name, decay_parameter) {
  if (!is.finite(decay_parameter) || decay_parameter <= 0) return(NA_real_)
  switch(
    model_name,
    exponential = log(2) / decay_parameter,
    power = 2^(1 / decay_parameter) - 1,
    gaussian = sqrt(log(2) / decay_parameter),
    NA_real_
  )
}

#' Relative weight w(t) at a given travel time.
#'
#' exponential exp(-lambda t); power (t + 1)^(-alpha); Gaussian exp(-beta t^2).
#' Normalised so w(0) = 1.
#'
#' @param model_name One of "exponential", "power", "gaussian".
#' @param time_min Travel time in minutes.
#' @param decay_parameter The fitted rate/exponent.
#' @return The relative weight at `time_min`.
decay_relative_weight <- function(model_name, time_min, decay_parameter) {
  switch(
    model_name,
    exponential = exp(-decay_parameter * time_min),
    power = (time_min + 1)^(-decay_parameter),
    gaussian = exp(-decay_parameter * time_min^2),
    stop("Unknown decay model: ", model_name, call. = FALSE)
  )
}
