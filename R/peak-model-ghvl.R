# ==============================================================================
# Generalized Haarhoff-Van der Linde peak model
# ==============================================================================

#' Create a generalized Haarhoff-Van der Linde peak model
#'
#' Describes peaks from an overloaded column, which rise steeply and trail off,
#' or the reverse. It has two kinds of skew: `asymmetry` of the band itself, and
#' `distortion` from a retention that depends on concentration.
#'
#' @return A `ghvl_peak_model` object.
#'
#' @details
#' With \eqn{z = (x - c)/w}, asymmetry \eqn{a} and distortion \eqn{d}, let
#' \eqn{u = \ln(1 + az)/a}. The model is
#' \deqn{f(x) = \frac{h}{|d|} \frac{\exp(-u^2/2)/(1 + az)}{1/(e^{|d|} - 1) + \Phi(\pm u)}}
#' where \eqn{\Phi} is the standard normal distribution function and the sign is
#' that of \eqn{d}. It is 0 where \eqn{1 + az \le 0}.
#'
#' A positive `distortion` gives a tailing peak and a negative one a fronting
#' peak. With \eqn{a = 0} this is the Haarhoff-Van der Linde function, and with
#' \eqn{d = 0} it is a log-normal peak of the Fraser-Suzuki family. With both at
#' 0 it is a Gaussian.
#'
#' `center`, `width` and `height` describe the band without distortion, so the
#' apex lies elsewhere when `distortion` is not 0. The area over the whole axis is
#' always \eqn{h w \sqrt{2\pi}}.
#'
#' @references
#' Haarhoff, P. C., & Van der Linde, H. J. (1966). Concentration dependence of
#' elution curves in non-ideal gas chromatography. *Analytical Chemistry*, 38(4),
#' 573-582.
#'
#' @examples
#' model <- ghvl_peak_model()
#' x <- seq(3, 7, by = 0.01)
#' light <- list(
#'   height = 20, center = 5, width = 0.2, asymmetry = 0, distortion = 0.1
#' )
#' heavy <- utils::modifyList(light, list(height = 100, distortion = 8))
#' plot(
#'   x,
#'   peak_model_value(model, x, heavy),
#'   type = "l",
#'   xlab = "Retention time (min)",
#'   ylab = "Simulated detector response (mAU)",
#'   main = "Simulated peaks: small load (dashed) and overload (solid)"
#' )
#' lines(x, peak_model_value(model, x, light), lty = 2)
#'
#' @family peak-models
#' @export
ghvl_peak_model <- function() {
  new_peak_model(
    name = "ghvl",
    n_params = 5L,
    param_names = c("height", "center", "width", "asymmetry", "distortion"),
    description = "Generalized Haarhoff-Van der Linde (overloaded peaks)"
  )
}

.ghvl_position <- function(x, center, width, asymmetry) {
  z <- (x - center) / width
  if (abs(asymmetry) < 1e-8) {
    return(list(u = z, slope = rep(1, length(z))))
  }
  slope <- 1 + asymmetry * z
  inside <- !is.na(slope) & slope > 0
  u <- ifelse(inside, 0, -Inf * sign(asymmetry))
  u[inside] <- log1p(asymmetry * z[inside]) / asymmetry
  u[is.na(x)] <- NA_real_
  list(u = u, slope = ifelse(inside, slope, 1))
}

#' @export
peak_model_value.ghvl_peak_model <- function(model, x, params) {
  w <- params$width
  a <- params$asymmetry
  d <- params$distortion
  if (!is.finite(w) || w <= 0 || !is.finite(a) || !is.finite(d)) {
    return(rep(NA_real_, length(x)))
  }
  at <- .ghvl_position(x, params$center, w, a)
  y <- exp(-0.5 * at$u^2) / at$slope
  if (abs(d) > 1e-8) {
    share <- stats::pnorm(if (d > 0) at$u else -at$u)
    y <- y / (abs(d) * (1 / expm1(abs(d)) + share))
  }
  params$height * y
}

#' @export
peak_model_bounds.ghvl_peak_model <- function(model, x_range, y_range) {
  span <- diff(x_range)
  list(
    lower = c(
      height = max(0, y_range[1]),
      center = x_range[1],
      width = min(0.001, span / 1000),
      asymmetry = -1.2,
      distortion = -20
    ),
    # `height` is that of the undistorted band, which an overloaded peak exceeds
    # or falls short of by a limited factor.
    upper = c(
      height = y_range[2] * 5,
      center = x_range[2],
      width = span / 2,
      asymmetry = 1.2,
      distortion = 20
    )
  )
}

#' @export
peak_model_initial_guess.ghvl_peak_model <- function(model, x, y, peak_idx) {
  top <- abs(y[peak_idx])
  base <- peak_model_initial_guess(gaussian_peak_model(), x, y, peak_idx)
  fwhm <- base$width * 2 * sqrt(2 * log(2))
  z <- seq(-8, 12, by = 0.02)
  known <- is.finite(x) & is.finite(y)
  best <- NULL
  # The apex and width move with the distortion, so try a few values and place
  # each shape on the observed apex and width.
  for (d in c(-8, -3, 0, 3, 8)) {
    unit <- peak_model_value(
      model,
      z,
      list(height = 1, center = 0, width = 1, asymmetry = 0, distortion = d)
    )
    wide <- diff(range(z[unit >= max(unit) / 2]))
    width <- fwhm / wide
    guess <- list(
      height = top / max(unit),
      center = x[peak_idx] - width * z[which.max(unit)],
      width = width,
      asymmetry = 0,
      distortion = d
    )
    miss <- sum((y - peak_model_value(model, x, guess))[known]^2)
    if (is.null(best) || miss < best$miss) {
      best <- list(guess = guess, miss = miss)
    }
  }
  best$guess
}

#' @export
peak_model_area.ghvl_peak_model <- function(model, params, x_range = NULL) {
  w <- params$width
  a <- params$asymmetry
  d <- params$distortion
  if (!is.finite(w) || w <= 0) {
    cli::cli_abort("{.arg width} must be a finite, positive number.")
  }
  if (!is.finite(a) || !is.finite(d)) {
    cli::cli_abort("{.arg asymmetry} and {.arg distortion} must be finite.")
  }
  whole <- params$height * w * sqrt(2 * pi)
  if (is.null(x_range)) {
    return(whole)
  }
  ends <- .ghvl_position(
    .validate_peak_area_range(x_range),
    params$center,
    w,
    a
  )$u
  # Share of the area to the left of each end.
  left <- stats::pnorm(ends)
  if (d > 1e-8) {
    left <- log1p(expm1(d) * left) / d
  } else if (d < -1e-8) {
    left <- 1 - log1p(expm1(-d) * stats::pnorm(-ends)) / -d
  }
  whole * (left[2] - left[1])
}
