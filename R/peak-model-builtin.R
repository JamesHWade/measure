# ==============================================================================
# Built-in Peak Models
#
# Core peak shape models: Gaussian, EMG, Bi-Gaussian, Lorentzian, Voigt
# ==============================================================================

# ==============================================================================
# Gaussian Model
# ==============================================================================

#' Create Gaussian Peak Model
#'
#' Creates a symmetric Gaussian peak model with three parameters:
#' height, center, and width (sigma).
#'
#' @return A `gaussian_peak_model` object.
#'
#' @details
#' The Gaussian function is:
#' \deqn{f(x) = h \cdot \exp\left(-\frac{(x - c)^2}{2\sigma^2}\right)}
#'
#' where `h` is height, `c` is center, and `sigma` is width.
#'
#' @examples
#' model <- gaussian_peak_model()
#' x <- seq(0, 10, by = 0.1)
#' params <- list(height = 1, center = 5, width = 1)
#' y <- peak_model_value(model, x, params)
#' plot(x, y, type = "l")
#'
#' @family peak-models
#' @export
gaussian_peak_model <- function() {
  new_peak_model(
    name = "gaussian",
    n_params = 3,
    param_names = c("height", "center", "width"),
    description = "Symmetric Gaussian peak"
  )
}

#' @export
peak_model_value.gaussian_peak_model <- function(model, x, params) {
  params$height * exp(-0.5 * ((x - params$center) / params$width)^2)
}

#' @export
peak_model_gradient.gaussian_peak_model <- function(model, x, params) {
  z <- (x - params$center) / params$width
  g <- params$height * exp(-0.5 * z^2)

  # Partial derivatives
  dg_dheight <- g / params$height
  dg_dcenter <- g * z / params$width
  dg_dwidth <- g * z^2 / params$width

  grad <- cbind(dg_dheight, dg_dcenter, dg_dwidth)
  colnames(grad) <- c("height", "center", "width")
  grad
}

#' @export
peak_model_bounds.gaussian_peak_model <- function(model, x_range, y_range) {
  list(
    lower = c(
      height = max(0, y_range[1]),
      center = x_range[1],
      width = 0.001
    ),
    upper = c(
      height = y_range[2] * 1.5,
      center = x_range[2],
      width = diff(x_range) / 2
    )
  )
}

#' @export
peak_model_initial_guess.gaussian_peak_model <- function(
  model,
  x,
  y,
  peak_idx
) {
  peak_height <- abs(y[peak_idx])
  peak_center <- x[peak_idx]

  # Estimate width from FWHM
  half_height <- peak_height / 2

  # Find left half-height
  left_idx <- peak_idx
  while (
    left_idx > 1 && !is.na(y[left_idx]) && abs(y[left_idx]) > half_height
  ) {
    left_idx <- left_idx - 1
  }

  # Find right half-height
  right_idx <- peak_idx
  n <- length(y)
  while (
    right_idx < n && !is.na(y[right_idx]) && abs(y[right_idx]) > half_height
  ) {
    right_idx <- right_idx + 1
  }

  # FWHM to sigma: sigma = FWHM / (2 * sqrt(2 * ln(2)))
  fwhm <- abs(x[right_idx] - x[left_idx])
  width <- fwhm / (2 * sqrt(2 * log(2)))
  width <- max(width, diff(range(x)) / 100)

  list(
    height = peak_height,
    center = peak_center,
    width = width
  )
}

#' @export
peak_model_area.gaussian_peak_model <- function(model, params, x_range = NULL) {
  if (is.null(x_range)) {
    return(params$height * params$width * sqrt(2 * pi))
  }

  bounds <- .validate_peak_area_range(x_range)
  .gaussian_peak_area(
    height = params$height,
    center = params$center,
    width = params$width,
    lower = bounds[1],
    upper = bounds[2]
  )
}

.gaussian_peak_area <- function(height, center, width, lower, upper) {
  if (!is.finite(width) || width <= 0) {
    cli::cli_abort("{.arg width} must be a finite, positive number.")
  }
  if (height == 0 || lower == upper) {
    return(0)
  }

  z_lower <- (lower - center) / width
  z_upper <- (upper - center) / width
  probability <- .normal_interval_probability(z_lower, z_upper)
  height * width * sqrt(2 * pi) * probability
}

.normal_interval_probability <- function(lower, upper) {
  if (lower >= upper) {
    return(0)
  }

  if (lower >= 0) {
    log_lower <- stats::pnorm(lower, lower.tail = FALSE, log.p = TRUE)
    log_upper <- stats::pnorm(upper, lower.tail = FALSE, log.p = TRUE)
    probability <- .exp_log_difference(log_lower, log_upper)
  } else if (upper <= 0) {
    log_upper <- stats::pnorm(upper, log.p = TRUE)
    log_lower <- stats::pnorm(lower, log.p = TRUE)
    probability <- .exp_log_difference(log_upper, log_lower)
  } else {
    probability <- stats::pnorm(upper) - stats::pnorm(lower)
  }

  if (probability == 0 && is.finite(lower) && is.finite(upper)) {
    probability <- stats::integrate(
      stats::dnorm,
      lower = lower,
      upper = upper,
      rel.tol = 1e-10,
      abs.tol = 0
    )$value
  }
  probability
}

.exp_log_difference <- function(log_larger, log_smaller) {
  if (is.infinite(log_larger) && log_larger < 0) {
    return(0)
  }
  if (log_smaller >= log_larger) {
    return(0)
  }

  exp(log_larger + log(-expm1(log_smaller - log_larger)))
}

# ==============================================================================
# EMG (Exponentially Modified Gaussian) Model
# ==============================================================================

#' Create EMG Peak Model
#'
#' Creates an Exponentially Modified Gaussian peak model with four parameters:
#' height, center, width (sigma), and tau (exponential decay constant).
#'
#' @return An `emg_peak_model` object.
#'
#' @details
#' The EMG function models asymmetric peaks with tailing, common in
#' chromatography. It is the convolution of a precursor Gaussian with a
#' one-sided exponential decay density. For positive `tau`, its value is:
#'
#' \deqn{
#' f(x) = \frac{h \sigma \sqrt{2\pi}}{\tau}
#' \exp\left(\frac{\sigma^2}{2\tau^2} - \frac{x-c}{\tau}\right)
#' \Phi\left(\frac{x-c}{\sigma} - \frac{\sigma}{\tau}\right)
#' }
#'
#' Here, `height` is the peak height of the precursor Gaussian, not the
#' observed EMG maximum. The integrated area is therefore
#' `height * width * sqrt(2 * pi)`. A non-positive `tau` returns the Gaussian
#' limit. Fitting constrains precursor height to be nonnegative but leaves its
#' upper bound unbounded because a long tail can make the observed apex much
#' smaller than the precursor height.
#'
#' @examples
#' model <- emg_peak_model()
#' x <- seq(0, 15, by = 0.1)
#' params <- list(height = 1, center = 5, width = 0.5, tau = 0.3)
#' y <- peak_model_value(model, x, params)
#' plot(x, y, type = "l")
#'
#' @family peak-models
#' @export
emg_peak_model <- function() {
  new_peak_model(
    name = "emg",
    n_params = 4,
    param_names = c("height", "center", "width", "tau"),
    description = "Exponentially Modified Gaussian (tailing)"
  )
}

#' @export
peak_model_value.emg_peak_model <- function(model, x, params) {
  if (params$tau <= 0) {
    # Degenerate to Gaussian
    return(params$height * exp(-0.5 * ((x - params$center) / params$width)^2))
  }

  height <- params$height
  if (height == 0) {
    return(rep(0, length(x)))
  }

  delta <- x - params$center
  z <- delta / params$width
  overflow_delta <- is.infinite(delta) & is.finite(x) & is.finite(params$center)
  if (any(overflow_delta)) {
    z[overflow_delta] <- x[overflow_delta] /
      params$width -
      params$center / params$width
  }
  log_k <- log(params$width) - log(params$tau)
  result <- rep(NA_real_, length(x))
  result[is.infinite(z)] <- 0

  finite_z <- is.finite(z)
  positive_infinite_z <- which(
    is.infinite(z) &
      z > 0 &
      is.finite(x) &
      is.finite(params$center)
  )
  if (!any(finite_z) && length(positive_infinite_z) == 0) {
    return(result)
  }

  z_finite <- z[finite_z]
  log_height <- log(abs(height))

  # If width / tau is beyond the finite double range, the exponential
  # displacement is below floating-point resolution and the model is Gaussian.
  if (log_k >= log(.Machine$double.xmax)) {
    result[finite_z] <- height * exp(-0.5 * z_finite^2)
    return(result)
  }

  k <- exp(log_k)

  if (length(positive_infinite_z) > 0) {
    log_delta <- .log_positive_difference(
      x[positive_infinite_z],
      params$center
    )
    log_offset <- log_delta - log(params$tau)
    finite_offset <- log_offset < log(.Machine$double.xmax)

    if (any(finite_offset)) {
      offset <- exp(log_offset[finite_offset])
      log_value <- log_height +
        log_k +
        0.5 * log(2 * pi) +
        0.5 * k^2 -
        offset
      result[positive_infinite_z[finite_offset]] <- sign(height) *
        exp(log_value)
    }
  }

  if (!any(finite_z)) {
    return(result)
  }

  on_gaussian_side <- z_finite <= k
  log_value <- numeric(length(z_finite))

  if (any(on_gaussian_side)) {
    z_left <- z_finite[on_gaussian_side]
    q <- k - z_left
    log_q <- log(q)

    # k - z can overflow when both terms are large. In that case, compute
    # log(k - z) as log(k + abs(z)) without constructing the sum.
    overflow <- is.infinite(q)
    if (any(overflow)) {
      log_abs_z <- log(-z_left[overflow])
      larger <- pmax(log_k, log_abs_z)
      log_q[overflow] <- larger +
        log1p(
          exp(-abs(log_k - log_abs_z))
        )
    }

    log_mills <- .log_normal_mills_ratio(q, log_q)
    log_value[on_gaussian_side] <- log_height +
      log_k -
      0.5 * z_left^2 +
      log_mills
  }

  on_exponential_side <- !on_gaussian_side
  if (any(on_exponential_side)) {
    z_right <- z_finite[on_exponential_side]
    log_value[on_exponential_side] <- log_height +
      log_k +
      0.5 * log(2 * pi) +
      k * (0.5 * k - z_right) +
      stats::pnorm(z_right - k, log.p = TRUE)
  }

  result[finite_z] <- sign(height) * exp(log_value)
  result
}

.log_positive_difference <- function(x, center) {
  center <- rep_len(center, length(x))
  delta <- x - center
  result <- rep(NA_real_, length(delta))
  finite_positive <- is.finite(delta) & delta > 0
  result[finite_positive] <- log(delta[finite_positive])

  overflow_positive <- is.infinite(delta) &
    delta > 0 &
    is.finite(x) &
    is.finite(center)
  if (any(overflow_positive)) {
    log_x <- log(x[overflow_positive])
    log_negative_center <- log(-center[overflow_positive])
    larger <- pmax(log_x, log_negative_center)
    result[overflow_positive] <- larger +
      log1p(exp(-abs(log_x - log_negative_center)))
  }

  result
}

.log_normal_mills_ratio <- function(q, log_q) {
  result <- numeric(length(q))
  use_log_cdf <- q <= 20

  if (any(use_log_cdf)) {
    q_moderate <- q[use_log_cdf]
    result[use_log_cdf] <- 0.5 *
      log(2 * pi) +
      0.5 * q_moderate^2 +
      stats::pnorm(-q_moderate, log.p = TRUE)
  }

  # For large q, the asymptotic expansion avoids cancellation in log(Phi(-q)).
  if (!all(use_log_cdf)) {
    inverse_q <- exp(-log_q[!use_log_cdf])
    inverse_q_squared <- inverse_q^2
    correction <- 1 +
      inverse_q_squared *
        (-1 +
          inverse_q_squared *
            (3 +
              inverse_q_squared *
                (-15 +
                  inverse_q_squared *
                    (105 +
                      inverse_q_squared *
                        (-945 +
                          inverse_q_squared *
                            (10395 - 135135 * inverse_q_squared))))))
    result[!use_log_cdf] <- -log_q[!use_log_cdf] + log(correction)
  }

  result
}

.emg_peak_mode <- function(params) {
  if (params$tau <= 0) {
    return(params$center)
  }

  log_k <- log(params$width) - log(params$tau)
  if (log_k >= log(.Machine$double.xmax)) {
    return(params$center)
  }
  k <- exp(log_k)

  if (k > 21) {
    # Write the normal Mills ratio as C(q) / q, q = k - z. The mode solves
    # z = k * (1 - C(q)). Solve for s = k * z near 1 to avoid cancellation
    # and losing a small standardized displacement with a large physical width.
    scaled_equation <- function(s) {
      inverse_q <- 1 / (k - s / k)
      u <- inverse_q^2
      correction <- 1 +
        u * (-3 + u * (15 + u * (-105 + u * (945 + u * (-10395 + 135135 * u)))))
      s - (k * inverse_q)^2 * correction
    }
    # The root is below 1; leave slack above it so endpoint roundoff cannot
    # remove the sign change in the near-Gaussian limit.
    s <- stats::uniroot(scaled_equation, c(0, 2), tol = 1e-12)$root
    return(params$center + params$tau * s)
  }

  # For a positive exponential convolution the mode is right of the Gaussian
  # center. In standardized coordinates it solves R(k - z) = 1 / k.
  equation <- function(z) {
    q <- k - z
    .log_normal_mills_ratio(q, log(abs(q))) + log_k
  }
  upper <- 1
  while (equation(upper) < 0) {
    upper <- 2 * upper
  }
  z <- stats::uniroot(equation, c(0, upper), tol = 1e-12)$root
  location <- params$center + params$width * z
  if (is.infinite(location) && params$center < 0) {
    location <- params$width * (params$center / params$width + z)
  }
  location
}

#' @export
peak_model_bounds.emg_peak_model <- function(model, x_range, y_range) {
  list(
    lower = c(
      height = 0,
      center = x_range[1],
      width = 0.001,
      tau = 0.001
    ),
    upper = c(
      # EMG height is the precursor Gaussian height. Its observed apex can be
      # substantially lower when the exponential tail is long, so it has no
      # finite upper bound derived from the observed y range.
      height = Inf,
      center = x_range[2],
      width = diff(x_range) / 2,
      tau = diff(x_range)
    )
  )
}

#' @export
peak_model_initial_guess.emg_peak_model <- function(model, x, y, peak_idx) {
  # Start with Gaussian estimate
  gauss_model <- gaussian_peak_model()
  gauss_guess <- peak_model_initial_guess(gauss_model, x, y, peak_idx)

  peak_height <- abs(y[peak_idx])
  peak_center <- x[peak_idx]
  half_height <- peak_height / 2

  # Find half-height points
  left_idx <- peak_idx
  while (
    left_idx > 1 && !is.na(y[left_idx]) && abs(y[left_idx]) > half_height
  ) {
    left_idx <- left_idx - 1
  }

  right_idx <- peak_idx
  n <- length(y)
  while (
    right_idx < n && !is.na(y[right_idx]) && abs(y[right_idx]) > half_height
  ) {
    right_idx <- right_idx + 1
  }

  # Measure asymmetry
  left_width <- abs(peak_center - x[left_idx])
  right_width <- abs(x[right_idx] - peak_center)
  asymmetry <- right_width - left_width

  # Estimate tau from asymmetry
  tau_estimate <- max(asymmetry, diff(range(x)) / 200)
  tau_estimate <- min(tau_estimate, diff(range(x)) / 3)

  # EMG width should be narrower (use left side)
  width_estimate <- left_width / sqrt(2 * log(2))
  width_estimate <- max(width_estimate, diff(range(x)) / 200)

  list(
    height = peak_height * 1.2,
    center = peak_center,
    width = width_estimate,
    tau = tau_estimate
  )
}

#' @export
peak_model_area.emg_peak_model <- function(model, params, x_range = NULL) {
  if (is.null(x_range)) {
    return(params$height * params$width * sqrt(2 * pi))
  }

  bounds <- .validate_peak_area_range(x_range)
  if (!is.finite(params$tau)) {
    cli::cli_abort("{.arg tau} must be finite.")
  }
  if (params$tau <= 0) {
    return(
      .gaussian_peak_area(
        height = params$height,
        center = params$center,
        width = params$width,
        lower = bounds[1],
        upper = bounds[2]
      )
    )
  }
  if (params$height == 0 || bounds[1] == bounds[2]) {
    return(0)
  }
  if (!is.finite(params$width) || params$width <= 0) {
    cli::cli_abort("{.arg width} must be a finite, positive number.")
  }
  if (!is.finite(params$center)) {
    cli::cli_abort("{.arg center} must be finite.")
  }

  # Center the integration variable at zero and scale it geometrically between
  # width and tau. This keeps translated narrow peaks resolvable and avoids
  # forming tau / width directly.
  log_width <- log(params$width)
  log_tau <- log(params$tau)
  log_scale <- log_width / 2 + log_tau / 2
  scale <- exp(log_scale)
  width_scaled <- exp(log_width - log_scale)
  tau_scaled <- exp(log_tau - log_scale)
  scaled_parameters <- params
  scaled_parameters$center <- 0
  scaled_parameters$width <- width_scaled
  scaled_parameters$tau <- tau_scaled

  if (
    !all(is.finite(c(scale, width_scaled, tau_scaled))) ||
      any(c(scale, width_scaled, tau_scaled) <= 0)
  ) {
    cli::cli_abort(
      "The EMG width and tau span a range that cannot be scaled for finite-interval integration."
    )
  }

  scaled_bounds <- .scale_area_endpoint_difference(
    bounds,
    params$center,
    scale
  )
  breaks <- scaled_bounds
  if (scaled_bounds[1] < 0 && scaled_bounds[2] > 0) {
    breaks <- c(breaks, 0)
  }

  for (shape_scale in c(width_scaled, tau_scaled)) {
    offsets <- c(-64, -32, -16, -8, -4, -2, -1, 1, 2, 4, 8, 16, 32, 64) *
      shape_scale
    candidates <- offsets[
      is.finite(offsets) &
        offsets > scaled_bounds[1] &
        offsets < scaled_bounds[2]
    ]
    breaks <- c(breaks, candidates)
  }
  breaks <- sort(unique(breaks))

  areas <- vapply(
    seq_len(length(breaks) - 1L),
    function(i) {
      stats::integrate(
        function(x) peak_model_value(model, x, scaled_parameters),
        lower = breaks[i],
        upper = breaks[i + 1L],
        subdivisions = 1000L,
        rel.tol = 1e-9,
        abs.tol = 0
      )$value
    },
    numeric(1)
  )
  scale * sum(areas)
}

.scale_area_endpoint_difference <- function(x, center, scale) {
  delta <- x - center
  scaled <- delta / scale

  overflow <- is.infinite(delta) & is.finite(x) & is.finite(center)
  if (any(overflow)) {
    scaled[overflow] <- x[overflow] / scale - center / scale
  }

  scaled
}

# ==============================================================================
# Bi-Gaussian Model
# ==============================================================================

#' Create Bi-Gaussian Peak Model
#'
#' Creates a Bi-Gaussian peak model with four parameters:
#' height, center, width_left, and width_right.
#'
#' @return A `bigaussian_peak_model` object.
#'
#' @details
#' The Bi-Gaussian function uses different widths on the left and right
#' sides of the peak, providing flexible asymmetry.
#'
#' @examples
#' model <- bigaussian_peak_model()
#' x <- seq(0, 10, by = 0.1)
#' params <- list(height = 1, center = 5, width_left = 0.8, width_right = 1.2)
#' y <- peak_model_value(model, x, params)
#' plot(x, y, type = "l")
#'
#' @family peak-models
#' @export
bigaussian_peak_model <- function() {
  new_peak_model(
    name = "bigaussian",
    n_params = 4,
    param_names = c("height", "center", "width_left", "width_right"),
    description = "Bi-Gaussian (asymmetric with two widths)"
  )
}

#' @export
peak_model_value.bigaussian_peak_model <- function(model, x, params) {
  y <- numeric(length(x))

  # Left side (x <= center)
  left_mask <- x <= params$center
  if (any(left_mask)) {
    y[left_mask] <- params$height *
      exp(-0.5 * ((x[left_mask] - params$center) / params$width_left)^2)
  }

  # Right side (x > center)
  right_mask <- x > params$center
  if (any(right_mask)) {
    y[right_mask] <- params$height *
      exp(-0.5 * ((x[right_mask] - params$center) / params$width_right)^2)
  }

  y
}

#' @export
peak_model_bounds.bigaussian_peak_model <- function(model, x_range, y_range) {
  list(
    lower = c(
      height = max(0, y_range[1]),
      center = x_range[1],
      width_left = 0.001,
      width_right = 0.001
    ),
    upper = c(
      height = y_range[2] * 1.5,
      center = x_range[2],
      width_left = diff(x_range) / 2,
      width_right = diff(x_range) / 2
    )
  )
}

#' @export
peak_model_initial_guess.bigaussian_peak_model <- function(
  model,
  x,
  y,
  peak_idx
) {
  peak_height <- abs(y[peak_idx])
  peak_center <- x[peak_idx]
  half_height <- peak_height / 2

  # Find half-height points
  left_idx <- peak_idx
  while (
    left_idx > 1 && !is.na(y[left_idx]) && abs(y[left_idx]) > half_height
  ) {
    left_idx <- left_idx - 1
  }

  right_idx <- peak_idx
  n <- length(y)
  while (
    right_idx < n && !is.na(y[right_idx]) && abs(y[right_idx]) > half_height
  ) {
    right_idx <- right_idx + 1
  }

  # Separate widths for each side
  fwhm_left <- 2 * abs(x[peak_idx] - x[left_idx])
  fwhm_right <- 2 * abs(x[right_idx] - x[peak_idx])

  width_left <- fwhm_left / (2 * sqrt(2 * log(2)))
  width_right <- fwhm_right / (2 * sqrt(2 * log(2)))

  min_width <- diff(range(x)) / 100
  width_left <- max(width_left, min_width)
  width_right <- max(width_right, min_width)

  list(
    height = peak_height,
    center = peak_center,
    width_left = width_left,
    width_right = width_right
  )
}

#' @export
peak_model_area.bigaussian_peak_model <- function(
  model,
  params,
  x_range = NULL
) {
  if (is.null(x_range)) {
    return(
      params$height * sqrt(pi / 2) * (params$width_left + params$width_right)
    )
  }

  bounds <- .validate_peak_area_range(x_range)
  center <- params$center
  area <- 0

  if (bounds[1] < center) {
    area <- area +
      .gaussian_peak_area(
        height = params$height,
        center = center,
        width = params$width_left,
        lower = bounds[1],
        upper = min(bounds[2], center)
      )
  }
  if (bounds[2] > center) {
    area <- area +
      .gaussian_peak_area(
        height = params$height,
        center = center,
        width = params$width_right,
        lower = max(bounds[1], center),
        upper = bounds[2]
      )
  }

  area
}

# ==============================================================================
# Lorentzian Model
# ==============================================================================

#' Create Lorentzian Peak Model
#'
#' Creates a Lorentzian (Cauchy) peak model with three parameters:
#' height, center, and gamma (half-width at half-maximum).
#'
#' @return A `lorentzian_peak_model` object.
#'
#' @details
#' The Lorentzian function has heavier tails than Gaussian and is commonly
#' used in spectroscopy.
#'
#' @examples
#' model <- lorentzian_peak_model()
#' x <- seq(0, 10, by = 0.1)
#' params <- list(height = 1, center = 5, gamma = 0.5)
#' y <- peak_model_value(model, x, params)
#' plot(x, y, type = "l")
#'
#' @family peak-models
#' @export
lorentzian_peak_model <- function() {
  new_peak_model(
    name = "lorentzian",
    n_params = 3,
    param_names = c("height", "center", "gamma"),
    description = "Lorentzian (Cauchy) peak"
  )
}

#' @export
peak_model_value.lorentzian_peak_model <- function(model, x, params) {
  params$height / (1 + ((x - params$center) / params$gamma)^2)
}

#' @export
peak_model_gradient.lorentzian_peak_model <- function(model, x, params) {
  z <- (x - params$center) / params$gamma
  denom <- 1 + z^2

  dg_dheight <- 1 / denom
  dg_dcenter <- 2 * params$height * z / (params$gamma * denom^2)
  dg_dgamma <- 2 * params$height * z^2 / (params$gamma * denom^2)

  grad <- cbind(dg_dheight, dg_dcenter, dg_dgamma)
  colnames(grad) <- c("height", "center", "gamma")
  grad
}

#' @export
peak_model_bounds.lorentzian_peak_model <- function(model, x_range, y_range) {
  span <- diff(x_range)
  list(
    lower = c(
      height = max(0, y_range[1]),
      center = x_range[1],
      gamma = min(0.001, span / 1000)
    ),
    upper = c(
      height = y_range[2] * 1.5,
      center = x_range[2],
      gamma = span / 2
    )
  )
}

#' @export
peak_model_initial_guess.lorentzian_peak_model <- function(
  model,
  x,
  y,
  peak_idx
) {
  peak_height <- abs(y[peak_idx])
  peak_center <- x[peak_idx]
  half_height <- peak_height / 2

  # For Lorentzian, gamma = HWHM (half-width at half-max)
  left_idx <- peak_idx
  while (
    left_idx > 1 && !is.na(y[left_idx]) && abs(y[left_idx]) > half_height
  ) {
    left_idx <- left_idx - 1
  }

  right_idx <- peak_idx
  n <- length(y)
  while (
    right_idx < n && !is.na(y[right_idx]) && abs(y[right_idx]) > half_height
  ) {
    right_idx <- right_idx + 1
  }

  gamma <- abs(x[right_idx] - x[left_idx]) / 2
  gamma <- max(gamma, diff(range(x)) / 1000)

  list(
    height = peak_height,
    center = peak_center,
    gamma = gamma
  )
}

#' @export
peak_model_area.lorentzian_peak_model <- function(
  model,
  params,
  x_range = NULL
) {
  gamma <- params$gamma
  if (!is.finite(gamma) || gamma <= 0) {
    cli::cli_abort("{.arg gamma} must be a finite, positive number.")
  }
  if (is.null(x_range)) {
    return(params$height * gamma * pi)
  }

  bounds <- .validate_peak_area_range(x_range)
  if (params$height == 0 || bounds[1] == bounds[2]) {
    return(0)
  }
  if (!is.finite(params$center)) {
    cli::cli_abort("{.arg center} must be finite.")
  }

  offsets <- bounds - params$center
  coordinate_scale <- if (all(is.finite(offsets))) {
    max(abs(offsets), gamma)
  } else {
    max(abs(bounds), abs(params$center), gamma)
  }
  coordinates <- .scale_area_endpoint_difference(
    bounds,
    params$center,
    coordinate_scale
  )
  lower <- coordinates[1]
  upper <- coordinates[2]
  gamma_scaled <- gamma / coordinate_scale

  numerator <- gamma_scaled * (upper - lower)
  denominator <- gamma_scaled^2 + lower * upper
  angle <- atan2(numerator, denominator)

  # Preserve the limiting angle when gamma is too small relative to the
  # absolute coordinate scale to remain representable after normalization.
  if (gamma_scaled == 0) {
    if (bounds[1] < params$center && bounds[2] > params$center) {
      angle <- pi
    } else if (bounds[1] == params$center || bounds[2] == params$center) {
      angle <- pi / 2
    } else {
      angle <- 0
    }
  }

  params$height * gamma * angle
}

# ==============================================================================
# Bi-Exponentially Modified Gaussian (BEMG) Model
# ==============================================================================

#' Create Bi-Exponentially Modified Gaussian (BEMG) Peak Model
#'
#' Creates a Bi-Exponentially Modified Gaussian peak model with five parameters:
#' height, center, width (Gaussian sigma), `tau_left` (fronting exponential time
#' constant), and `tau_right` (tailing exponential time constant).
#'
#' @return A `bemg_peak_model` object.
#'
#' @details
#' The BEMG distribution is the convolution of a Gaussian
#' \eqn{\mathcal{N}(c, \sigma^2)} with an asymmetric Laplace kernel having
#' fronting decay \eqn{\tau_{\mathrm{left}} \ge 0} and tailing decay
#' \eqn{\tau_{\mathrm{right}} \ge 0}. It models symmetric, fronting, tailing,
#' and doubly asymmetric chromatographic peaks within a single smooth family:
#'
#' \deqn{f(x) = \frac{\tau_{\mathrm{left}}}{\tau_{\mathrm{left}} + \tau_{\mathrm{right}}}
#'   f_{\mathrm{EMG}}(-x; -c, \sigma, \tau_{\mathrm{left}}) +
#'   \frac{\tau_{\mathrm{right}}}{\tau_{\mathrm{left}} + \tau_{\mathrm{right}}}
#'   f_{\mathrm{EMG}}(x; c, \sigma, \tau_{\mathrm{right}})}
#'
#' When \eqn{\tau_{\mathrm{left}} = 0}, the model reduces to the right-tailing
#' EMG ([emg_peak_model()]); when \eqn{\tau_{\mathrm{right}} = 0}, it reduces to
#' a left-fronting reflected EMG; when both are zero, it reduces to a symmetric
#' Gaussian ([gaussian_peak_model()]). The total area over
#' \eqn{(-\infty, \infty)} is \eqn{h \sigma \sqrt{2\pi}}.
#'
#' @references
#' Oboril, J., Haas, C. P., Lubbesmeyer, M., Nicholls, R., Gressling, T.,
#' Jensen, K. F., Volpin, G., & Hillenbrand, J. (2024). Automated processing of
#' chromatograms: a comprehensive python package with a GUI for intelligent peak
#' identification and deconvolution in chemical reaction analysis. *Digital
#' Discovery*, 3(10), 2041-2051. \doi{10.1039/D4DD00214H}
#'
#' Lan, K., & Jorgenson, J. W. (2001). A hybrid of exponential and Gaussian
#' functions as a simple model of asymmetric chromatographic peaks.
#' *Journal of Chromatography A*, 915(1-2), 1-13.
#'
#' @examples
#' # Simulate an asymmetric chromatographic peak with mild fronting (tau_left)
#' # and pronounced tailing (tau_right); inspect the broader right-hand tail
#' # relative to the leading edge and the shifted mode past center = 5 min.
#' model <- bemg_peak_model()
#' x <- seq(0, 10, by = 0.05)
#' params <- list(
#'   height = 100,
#'   center = 5,
#'   width = 0.3,
#'   tau_left = 0.1,
#'   tau_right = 0.5
#' )
#' y <- peak_model_value(model, x, params)
#' plot(
#'   x,
#'   y,
#'   type = "l",
#'   xlab = "Retention time (min)",
#'   ylab = "Simulated detector response (mAU)",
#'   main = "Simulated BEMG chromatographic peak (fronting + tailing)"
#' )
#'
#' @family peak-models
#' @export
bemg_peak_model <- function() {
  new_peak_model(
    name = "bemg",
    n_params = 5L,
    param_names = c("height", "center", "width", "tau_left", "tau_right"),
    description = "Bi-Exponentially Modified Gaussian (fronting and tailing)"
  )
}

#' @export
peak_model_value.bemg_peak_model <- function(model, x, params) {
  tau_left <- params$tau_left
  tau_right <- params$tau_right

  if (!is.finite(tau_left) || !is.finite(tau_right)) {
    return(rep(NA_real_, length(x)))
  }

  tau_left <- max(0, tau_left)
  tau_right <- max(0, tau_right)
  tau_sum <- tau_left + tau_right

  if (tau_sum <= 0) {
    return(params$height * exp(-0.5 * ((x - params$center) / params$width)^2))
  }

  emg <- emg_peak_model()
  out <- numeric(length(x))

  if (tau_left > 0) {
    w_left <- tau_left / tau_sum
    left_params <- list(
      height = params$height,
      center = -params$center,
      width = params$width,
      tau = tau_left
    )
    out <- out + w_left * peak_model_value(emg, -x, left_params)
  }

  if (tau_right > 0) {
    w_right <- tau_right / tau_sum
    right_params <- list(
      height = params$height,
      center = params$center,
      width = params$width,
      tau = tau_right
    )
    out <- out + w_right * peak_model_value(emg, x, right_params)
  }

  out
}

.bemg_peak_mode <- function(params) {
  tau_left <- max(0, params$tau_left)
  tau_right <- max(0, params$tau_right)
  if (tau_left <= 0 && tau_right <= 0) {
    return(params$center)
  }
  if (tau_left <= 0) {
    return(.emg_peak_mode(list(
      height = params$height,
      center = params$center,
      width = params$width,
      tau = tau_right
    )))
  }
  if (tau_right <= 0) {
    return(
      -.emg_peak_mode(list(
        height = params$height,
        center = -params$center,
        width = params$width,
        tau = tau_left
      ))
    )
  }

  # Mode of a unimodal convolution lies strictly between the left-EMG mode
  # and the right-EMG mode.
  left_mode <- -.emg_peak_mode(list(
    height = 1,
    center = -params$center,
    width = params$width,
    tau = tau_left
  ))
  right_mode <- .emg_peak_mode(list(
    height = 1,
    center = params$center,
    width = params$width,
    tau = tau_right
  ))
  model <- bemg_peak_model()
  unit_params <- params
  unit_params$height <- 1
  stats::optimize(
    function(x) peak_model_value(model, x, unit_params),
    interval = sort(c(left_mode, right_mode)),
    maximum = TRUE,
    tol = 1e-12
  )$maximum
}

#' @export
peak_model_bounds.bemg_peak_model <- function(model, x_range, y_range) {
  span <- diff(x_range)
  min_width <- min(0.001, span / 1000)
  list(
    lower = c(
      height = 0,
      center = x_range[1],
      width = min_width,
      tau_left = 0,
      tau_right = 0
    ),
    upper = c(
      height = Inf,
      center = x_range[2],
      width = span / 2,
      tau_left = span,
      tau_right = span
    )
  )
}

#' @export
peak_model_initial_guess.bemg_peak_model <- function(model, x, y, peak_idx) {
  peak_height <- abs(y[peak_idx])
  peak_center <- x[peak_idx]
  half_height <- peak_height / 2

  left_idx <- peak_idx
  while (
    left_idx > 1 && !is.na(y[left_idx]) && abs(y[left_idx]) > half_height
  ) {
    left_idx <- left_idx - 1L
  }
  right_idx <- peak_idx
  n <- length(y)
  while (
    right_idx < n && !is.na(y[right_idx]) && abs(y[right_idx]) > half_height
  ) {
    right_idx <- right_idx + 1L
  }

  left_hw <- abs(peak_center - x[left_idx])
  right_hw <- abs(x[right_idx] - peak_center)
  span <- diff(range(x, na.rm = TRUE))
  min_scale <- max(span / 200, 1e-4)

  narrow_hw <- max(min(left_hw, right_hw), min_scale)
  width_est <- max(narrow_hw / sqrt(2 * log(2)), min_scale)

  tau_right <- max(right_hw - left_hw, min_scale * 0.5)
  tau_left <- max(left_hw - right_hw, min_scale * 0.5)
  tau_right <- min(tau_right, span / 3)
  tau_left <- min(tau_left, span / 3)

  list(
    height = peak_height * 1.2,
    center = peak_center,
    width = width_est,
    tau_left = tau_left,
    tau_right = tau_right
  )
}

#' @export
peak_model_area.bemg_peak_model <- function(model, params, x_range = NULL) {
  if (!is.finite(params$width) || params$width <= 0) {
    cli::cli_abort("{.arg width} must be a finite, positive number.")
  }
  if (!is.finite(params$tau_left) || !is.finite(params$tau_right)) {
    cli::cli_abort("{.arg tau_left} and {.arg tau_right} must be finite.")
  }

  if (is.null(x_range)) {
    return(params$height * params$width * sqrt(2 * pi))
  }

  bounds <- .validate_peak_area_range(x_range)
  if (params$height == 0 || bounds[1] == bounds[2]) {
    return(0)
  }

  tau_left <- max(0, params$tau_left)
  tau_right <- max(0, params$tau_right)
  tau_sum <- tau_left + tau_right

  if (tau_sum <= 0) {
    return(.gaussian_peak_area(
      height = params$height,
      center = params$center,
      width = params$width,
      lower = bounds[1],
      upper = bounds[2]
    ))
  }

  emg <- emg_peak_model()
  area <- 0

  if (tau_left > 0) {
    w_left <- tau_left / tau_sum
    left_params <- list(
      height = params$height,
      center = -params$center,
      width = params$width,
      tau = tau_left
    )
    area <- area +
      w_left *
        peak_model_area(emg, left_params, x_range = c(-bounds[2], -bounds[1]))
  }

  if (tau_right > 0) {
    w_right <- tau_right / tau_sum
    right_params <- list(
      height = params$height,
      center = params$center,
      width = params$width,
      tau = tau_right
    )
    area <- area +
      w_right * peak_model_area(emg, right_params, x_range = bounds)
  }

  area
}

# ==============================================================================
# Fraser-Suzuki Skewed Gaussian Model
# ==============================================================================

#' Create Fraser-Suzuki Skewed Gaussian Peak Model
#'
#' Creates a Fraser-Suzuki asymmetric peak model with four parameters:
#' `height` (exact apex height), `center` (exact apex location), `width`
#' (Gaussian width parameter), and `asymmetry` (skew parameter; positive for
#' tailing, negative for fronting, zero for symmetric Gaussian).
#'
#' @return A `fraser_suzuki_peak_model` object.
#'
#' @details
#' The Fraser-Suzuki function is:
#' \deqn{f(x) = h \exp\left(-\frac{1}{2 a^2}\left[\ln\left(1 + \frac{a(x - c)}{w}\right)\right]^2\right)}
#' for \eqn{1 + a(x - c)/w > 0}, and 0 otherwise.
#'
#' Unlike EMG, `center` is always the exact peak apex and `height` is always the
#' exact apex height. As \eqn{a \to 0}, the model converges smoothly to a
#' symmetric Gaussian with standard deviation `width`. Positive `asymmetry`
#' produces right-tailing peaks and negative `asymmetry` produces left-fronting
#' peaks. The analytical area over \eqn{(-\infty, \infty)} is
#' \eqn{h w \sqrt{2\pi} \exp(a^2 / 2)}.
#'
#' @references
#' Fraser, R. D. B., & Suzuki, E. (1969). Resolution of overlapping bands:
#' functions for simulating band shapes. *Analytical Chemistry*, 41(1), 37-39.
#'
#' Di Marco, V. B., & Bombi, G. G. (2001). Mathematical functions for the
#' representation of chromatographic peaks. *Journal of Chromatography A*,
#' 931(1-2), 1-30.
#'
#' @examples
#' # Simulate a right-tailing Fraser-Suzuki chromatographic peak (asymmetry > 0);
#' # inspect how the apex remains exactly at center = 5 min while the trailing
#' # half-width exceeds the leading half-width.
#' model <- fraser_suzuki_peak_model()
#' x <- seq(0, 10, by = 0.05)
#' params <- list(height = 100, center = 5, width = 0.4, asymmetry = 0.25)
#' y <- peak_model_value(model, x, params)
#' plot(
#'   x,
#'   y,
#'   type = "l",
#'   xlab = "Retention time (min)",
#'   ylab = "Simulated detector response (mAU)",
#'   main = "Simulated Fraser-Suzuki peak (asymmetry = 0.25)"
#' )
#'
#' @family peak-models
#' @export
fraser_suzuki_peak_model <- function() {
  new_peak_model(
    name = "fraser_suzuki",
    n_params = 4L,
    param_names = c("height", "center", "width", "asymmetry"),
    description = "Fraser-Suzuki skewed Gaussian (fronting and tailing)"
  )
}

#' @export
peak_model_value.fraser_suzuki_peak_model <- function(model, x, params) {
  h <- params$height
  c0 <- params$center
  w <- params$width
  a <- params$asymmetry

  if (!is.finite(w) || w <= 0 || !is.finite(a)) {
    return(rep(NA_real_, length(x)))
  }

  z <- (x - c0) / w
  if (abs(a) < 1e-8) {
    return(h * exp(-0.5 * z^2))
  }

  arg <- a * z
  y <- numeric(length(x))
  inside <- is.finite(arg) & (1 + arg > 0)
  if (any(inside)) {
    u <- log1p(arg[inside]) / a
    y[inside] <- h * exp(-0.5 * u^2)
  }
  y[is.na(x)] <- NA_real_
  y
}

#' @export
peak_model_gradient.fraser_suzuki_peak_model <- function(model, x, params) {
  h <- params$height
  c0 <- params$center
  w <- params$width
  a <- params$asymmetry

  n <- length(x)
  z <- (x - c0) / w

  if (abs(a) < 1e-6) {
    # Exact Taylor expansion around a = 0 avoids 0/0 cancellation:
    # u(a) = z - 0.5*a*z^2 + (1/3)*a^2*z^3
    # du/da = -0.5*z^2 + (2/3)*a*z^3
    u <- z - 0.5 * a * z^2 + (1 / 3) * a^2 * z^3
    du_dz <- 1 - a * z + a^2 * z^2
    du_da <- -0.5 * z^2 + (2 / 3) * a * z^3
    g <- exp(-0.5 * u^2)
    f <- h * g

    grad <- cbind(
      height = g,
      center = f * u * du_dz / w,
      width = f * u * du_dz * z / w,
      asymmetry = -f * u * du_da
    )
    return(grad)
  }

  arg <- a * z
  inside <- is.finite(arg) & (1 + arg > 0)
  dg_dh <- numeric(n)
  dg_dc <- numeric(n)
  dg_dw <- numeric(n)
  dg_da <- numeric(n)

  if (any(inside)) {
    z_in <- z[inside]
    arg_in <- arg[inside]
    denom <- 1 + arg_in
    u <- log1p(arg_in) / a
    g <- exp(-0.5 * u^2)
    f <- h * g

    du_dz <- 1 / denom
    du_da <- (z_in / denom - u) / a

    dg_dh[inside] <- g
    dg_dc[inside] <- f * u * du_dz / w
    dg_dw[inside] <- f * u * du_dz * z_in / w
    dg_da[inside] <- -f * u * du_da
  }

  cbind(
    height = dg_dh,
    center = dg_dc,
    width = dg_dw,
    asymmetry = dg_da
  )
}

#' @export
peak_model_bounds.fraser_suzuki_peak_model <- function(
  model,
  x_range,
  y_range
) {
  span <- diff(x_range)
  min_width <- min(0.001, span / 1000)
  list(
    lower = c(
      height = max(0, y_range[1]),
      center = x_range[1],
      width = min_width,
      asymmetry = -1.5
    ),
    upper = c(
      height = y_range[2] * 1.5,
      center = x_range[2],
      width = span / 2,
      asymmetry = 1.5
    )
  )
}

#' @export
peak_model_initial_guess.fraser_suzuki_peak_model <- function(
  model,
  x,
  y,
  peak_idx
) {
  peak_height <- abs(y[peak_idx])
  peak_center <- x[peak_idx]
  n <- length(y)

  # Half-height crossings for width
  half_height <- peak_height * 0.5
  left_50 <- peak_idx
  while (left_50 > 1L && !is.na(y[left_50]) && abs(y[left_50]) > half_height) {
    left_50 <- left_50 - 1L
  }
  right_50 <- peak_idx
  while (
    right_50 < n && !is.na(y[right_50]) && abs(y[right_50]) > half_height
  ) {
    right_50 <- right_50 + 1L
  }

  # 10%-height crossings for exact Fraser-Suzuki asymmetry:
  # As = b_0.10 / a_0.10 = exp(a * sqrt(2 * log(10)))
  tenth_height <- peak_height * 0.1
  left_10 <- peak_idx
  while (left_10 > 1L && !is.na(y[left_10]) && abs(y[left_10]) > tenth_height) {
    left_10 <- left_10 - 1L
  }
  right_10 <- peak_idx
  while (
    right_10 < n && !is.na(y[right_10]) && abs(y[right_10]) > tenth_height
  ) {
    right_10 <- right_10 + 1L
  }

  a10 <- abs(peak_center - x[left_10])
  b10 <- abs(x[right_10] - peak_center)
  asym <- if (a10 > 0 && b10 > 0) {
    log(b10 / a10) / sqrt(2 * log(10))
  } else {
    0
  }
  asym <- min(max(asym, -1.2), 1.2)

  fwhm <- abs(x[right_50] - x[left_50])
  k0 <- sqrt(2 * log(2))
  # Exact FWHM = (width / a) * (exp(a * k0) - exp(-a * k0)) = 2 * width * sinh(a * k0) / a
  width_est <- if (abs(asym) < 1e-6) {
    fwhm / (2 * k0)
  } else {
    fwhm * asym / (2 * sinh(asym * k0))
  }
  span <- diff(range(x, na.rm = TRUE))
  width_est <- max(width_est, span / 200)

  list(
    height = peak_height,
    center = peak_center,
    width = width_est,
    asymmetry = asym
  )
}

#' @export
peak_model_area.fraser_suzuki_peak_model <- function(
  model,
  params,
  x_range = NULL
) {
  h <- params$height
  c0 <- params$center
  w <- params$width
  a <- params$asymmetry

  if (!is.finite(w) || w <= 0) {
    cli::cli_abort("{.arg width} must be a finite, positive number.")
  }
  if (!is.finite(a)) {
    cli::cli_abort("{.arg asymmetry} must be finite.")
  }

  if (is.null(x_range)) {
    return(h * w * sqrt(2 * pi) * exp(0.5 * a^2))
  }

  bounds <- .validate_peak_area_range(x_range)
  if (h == 0 || bounds[1] == bounds[2]) {
    return(0)
  }

  if (abs(a) < 1e-8) {
    return(.gaussian_peak_area(
      height = h,
      center = c0,
      width = w,
      lower = bounds[1],
      upper = bounds[2]
    ))
  }

  # Support is 1 + a*(x - c0)/w > 0:
  # For a > 0: x > c0 - w/a; for a < 0: x < c0 - w/a.
  edge <- c0 - w / a
  lo <- bounds[1]
  hi <- bounds[2]

  if (a > 0) {
    if (hi <= edge) {
      return(0)
    }
    u_lo <- if (lo <= edge) -Inf else log1p(a * (lo - c0) / w) / a
    u_hi <- log1p(a * (hi - c0) / w) / a
    prob <- .normal_interval_probability(u_lo - a, u_hi - a)
  } else {
    if (lo >= edge) {
      return(0)
    }
    # For a < 0, u(x) = log1p(a*(x - c0)/w) / a increases as x increases:
    # as x -> -Inf, a*(x-c0)/w -> +Inf, log1p -> +Inf, dividing by a < 0 -> -Inf.
    # as x -> edge^-, 1 + a*(x-c0)/w -> 0^+, log1p -> -Inf, dividing by a < 0 -> +Inf.
    u_lo <- log1p(a * (lo - c0) / w) / a
    u_hi <- if (hi >= edge) Inf else log1p(a * (hi - c0) / w) / a
    prob <- .normal_interval_probability(u_lo - a, u_hi - a)
  }

  h * w * sqrt(2 * pi) * exp(0.5 * a^2) * prob
}

# ==============================================================================
# Registration
# ==============================================================================

#' Register Core Peak Models
#'
#' Registers the built-in peak models. Called from `.onLoad()`.
#'
#' @return Invisible `NULL`.
#' @noRd
.register_core_peak_models <- function() {
  register_peak_model(
    name = "gaussian",
    constructor = gaussian_peak_model,
    pack_name = "measure",
    description = "Symmetric Gaussian peak"
  )

  register_peak_model(
    name = "emg",
    constructor = emg_peak_model,
    pack_name = "measure",
    description = "Exponentially Modified Gaussian (tailing)"
  )

  register_peak_model(
    name = "bemg",
    constructor = bemg_peak_model,
    pack_name = "measure",
    description = "Bi-Exponentially Modified Gaussian (fronting and tailing)"
  )

  register_peak_model(
    name = "fraser_suzuki",
    constructor = fraser_suzuki_peak_model,
    pack_name = "measure",
    description = "Fraser-Suzuki skewed Gaussian (fronting and tailing)"
  )

  register_peak_model(
    name = "ghvl",
    constructor = ghvl_peak_model,
    pack_name = "measure",
    description = "Generalized Haarhoff-Van der Linde (overloaded peaks)"
  )

  register_peak_model(
    name = "bigaussian",
    constructor = bigaussian_peak_model,
    pack_name = "measure",
    description = "Bi-Gaussian (asymmetric with two widths)"
  )

  register_peak_model(
    name = "lorentzian",
    constructor = lorentzian_peak_model,
    pack_name = "measure",
    description = "Lorentzian (Cauchy) peak"
  )

  invisible(NULL)
}
