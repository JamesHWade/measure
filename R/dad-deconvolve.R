# ==============================================================================
# DAD/PDA decomposition: one result contract for every engine
# ==============================================================================

#' Separate overlapping peaks in a DAD run
#'
#' `measure_dad_deconvolve()` splits a time by wavelength window into components,
#' each with an elution profile and a spectrum. It also reports whether the data
#' settle that answer. Read `status` before you use any number.
#'
#' @param data A result of [measure_dad_prepare()], a numeric matrix, or a
#'   [measure_acquisition()].
#' @inheritParams measure_dad_purity
#' @param time_range,wavelength_range Optional increasing pairs that select the
#'   peak. They apply after preparation, so a baseline sees the whole run.
#' @param n_components A number of components, or `"auto"` to compare counts up to
#'   `max_components`.
#' @param max_components Largest count that `"auto"` tries.
#' @param engine `"native"`, or `"mocca2"` for the optional Python backend. See
#'   [measure_dad_engines()].
#' @param method `"parametric"` fits a peak shape to every component. `"mcr_als"`
#'   (native only) assumes no shape.
#' @param shape Peak shape for `"parametric"`. `"auto"` starts with `"bemg"` and
#'   tries others only when that misses the data: see *Peak shape*. Name one to
#'   keep it: `"bemg"`, `"emg"`, `"fraser_suzuki"`, `"ghvl"`, `"bigaussian"`,
#'   `"bigaussian_tailing"` or `"gaussian"`. Not every engine has every shape.
#' @param profile_refinement `"nonnegative"` drops the peak shape after the fit
#'   and solves for non-negative profiles.
#' @param unimodality For `"mcr_als"`, allow only one maximum per profile?
#' @param response_wavelength Wavelength at which `height` and `area` are
#'   reported. The nearest channel is used. The default is each component's own
#'   maximum. Set it when you compare runs.
#' @param min_snr,min_points Smallest signal-to-noise ratio, and fewest scans
#'   above a tenth of the peak height, that support a decomposition.
#' @param min_r2 Smallest explained variance of a usable fit.
#' @param min_improvement,min_explained A further component must remove at least
#'   this fraction of the residual, and at least this fraction of the signal
#'   energy. When the spectra alone call for it, it only has to fit better than
#'   chance.
#' @param max_spectral_cosine Two components with more similar spectra than this
#'   cannot be told apart by their spectra.
#' @param max_overlap Components with the same spectrum still count as separate
#'   when less than this fraction of the smaller one lies under the other.
#' @param max_area_shift Largest fraction by which an area may be open before the
#'   split is called unidentifiable. It applies to `total_area`. With a fitted
#'   peak shape it is compared with twice the standard error and with a second
#'   solution. Without one it is compared with the whole range of the area.
#' @param max_noise_ratio Largest residual, as a multiple of the noise, at which
#'   a fit without a peak shape counts as complete.
#' @param r2_threshold Share of the squared signal that a fit must explain, which
#'   is also where MOCCA2 stops adding components. A fit below it whose residual
#'   is clearly larger than the noise is not usable. Reaching it proves nothing.
#' @param max_iter,tol Limits for the native engine. MOCCA2 sets its own.
#' @param seed Seed for the random start of the MOCCA2 spectral clustering. R's
#'   random numbers are not touched.
#'
#' @section Status:
#' `status` is one of these. Only the first two are usable:
#'
#' * `"resolved"`: two or more components, and both the spectra and the fit
#'   support that number.
#' * `"single_component"`: one component explains the data. It cannot rule out a
#'   second compound with the same spectrum under the same peak, or one that
#'   rises and falls at exactly the same times.
#' * `"ambiguous_count"`: more than one count is defensible. See `candidates`.
#' * `"unidentifiable"`: the components have nearly the same spectrum and overlap,
#'   or their areas can shift freely, so other splits fit as well.
#' * `"not_converged"`: the optimizer stopped before it finished.
#' * `"failed"`: the fit gave an error or explains too little.
#' * `"saturation_limited"`: saturated readings are in the window.
#' * `"insufficient_support"`: too few scans, too little signal, or a peak cut off
#'   by the window.
#'
#' Several problems can occur together. `status` names the most serious one, and
#' `conditions` lists them all. Rows with `blocks = FALSE` are notes that leave
#' the result usable.
#'
#' @section How the count is judged:
#' Two kinds of evidence must agree. The first is the number of spectrally
#' distinct components, from singular values compared with the noise. It assumes
#' no peak shape. The second is the smallest number of fitted components after
#' which one more does not help. Two peaks with the same spectrum add to the
#' second count and not the first, which makes the result ambiguous unless the
#' peaks are separated in time.
#'
#' An optimizer can get stuck, so that one more component does not help although
#' two more would. While a fit leaves real signal behind, one further count is
#' tried before the search ends.
#'
#' @section Peak shape:
#' A fit with the wrong shape can look good and still split the area wrongly. So
#' when the residual is more than 1.5 times the noise, or the count depends on the
#' shape, other shapes are fitted too: `"bemg"` for tailing from the instrument,
#' `"fraser_suzuki"` for skewed peaks, and `"ghvl"` for an overloaded column (see
#' [ghvl_peak_model()]). `shape_comparison` lists them.
#'
#' With `shape = "auto"`, the best fit is shown, or a simpler shape that fits as
#' well. A note, `"shape_replaced"`, says so when it is not `"bemg"`. MOCCA2 has no
#' `"ghvl"`, so the native engine fits that one for comparison only.
#'
#' The result is not usable in two more cases:
#'
#' * Another shape fits about as well but moves an area by more than
#'   `max_area_shift` (`"shapes_disagree"`).
#' * One more component, of any shape, removes at least `min_improvement` of the
#'   squared residual (`"count_not_settled"`). One odd peak can also imitate two
#'   ordinary ones. So a shape that replaces `"bemg"` must fit clearly better than
#'   `"bemg"` does with one more component.
#'
#' A shape you name is checked the same way, but never replaced. For a
#' calibration, consider naming one shape, so that all runs are integrated alike.
#'
#' @section Area range:
#' `area_low` and `area_high` show how far each area can move if you require only
#' non-negative profiles and spectra, for one overlapping pair at a time. A wide
#' range means the split depends on the assumed peak shape. It is not a
#' confidence interval.
#'
#' Both columns, and `area_se`, belong to `area` at `response_wavelength`. Whether
#' the split is usable is judged on `total_area`. So check them when you report a
#' component at a wavelength where it absorbs weakly.
#'
#' `area_se` is the standard error of the area with the fitted shape. It covers
#' noise and the trade-off between overlapping peaks. When the shape misses the
#' data, the residuals form lobes instead of speckle, and the error grows to
#' match. It is an approximation: for barely separated peaks it can be too small,
#' and it is missing when no shape was fitted.
#'
#' Sometimes two quite different splits fit equally well with the same shape.
#' When areas can move, the fit is repeated from both ends of the range, and a
#' second solution makes the result `"unidentifiable"`.
#'
#' @section Descriptors:
#' `tidy(x, "descriptors")` gives the definition and unit of every column in
#' `components`.
#'
#' @return A `measure_dad_deconvolution`, a list with
#'
#'   * `status`, `usable`, `conditions`: see *Status*.
#'   * `n_components`, `supported_counts`: the count shown, and every count the
#'     data support.
#'   * `candidates`: one row per count tried, with the fit, convergence, largest
#'     spectral cosine and whether the count is supported. `candidate_fits` holds
#'     the profiles and spectra of each.
#'   * `components`: one row per component.
#'   * `shape_comparison`: when shapes were compared, the residual of each at the
#'     count shown and one more, and the largest difference from the areas shown.
#'   * `profiles` (time by component), `spectra` (component by wavelength, each
#'     with unit length), `wavelength_areas`, `reconstruction`, `residuals`.
#'   * `r_squared`, `rmse`, `noise_ratio`: fit statistics. `noise_ratio` is the
#'     residual relative to the noise and is near 1 for a complete fit. High
#'     explained variance does not show that the split is right.
#'   * `spectral_cosine`, `profile_overlap`, `purity`.
#'   * `ms_evidence`: for an acquisition with MS scans, the scan nearest each
#'     apex.
#'   * `signal`: the prepared window, with the raw array and every operation.
#'   * `engine`, `settings`: the engine, its version and every setting.
#'   * `times`, `wavelengths`, `units`, `caveat`.
#'
#' A component is a mathematical term in a model. It is not an identified
#' compound.
#'
#' @references
#' Oboril, J., Haas, C. P., Lubbesmeyer, M., Nicholls, R., Gressling, T.,
#' Jensen, K. F., Volpin, G., & Hillenbrand, J. (2024). Automated processing of
#' chromatograms: a comprehensive python package with a GUI for intelligent peak
#' identification and deconvolution in chemical reaction analysis. *Digital
#' Discovery*, 3(10), 2041-2051. \doi{10.1039/D4DD00214H}
#'
#' Jaumot, J., de Juan, A., & Tauler, R. (2015). MCR-ALS GUI 2.0: New features
#' and applications. *Chemometrics and Intelligent Laboratory Systems*, 140,
#' 1-12.
#'
#' @family dad-analysis
#' @examples
#' times <- seq(0, 4, by = 0.02)
#' wavelengths <- seq(220, 320, by = 4)
#' set.seed(1)
#' noise <- rnorm(length(times) * length(wavelengths), sd = 0.05)
#' early <- 100 * exp(-0.5 * ((times - 1.9) / 0.1)^2)
#' late <- 60 * exp(-0.5 * ((times - 2.15) / 0.1)^2)
#' spectrum_a <- exp(-0.5 * ((wavelengths - 250) / 12)^2)
#' spectrum_b <- exp(-0.5 * ((wavelengths - 280) / 12)^2)
#'
#' # Different spectra: the two peaks can be separated.
#' different <- outer(early, spectrum_a) + outer(late, spectrum_b) + noise
#' measure_dad_deconvolve(
#'   different, times = times, wavelengths = wavelengths, shape = "gaussian"
#' )
#'
#' # The same spectrum: the count is ambiguous, and the result says so.
#' same <- outer(early + late, spectrum_a) + noise
#' measure_dad_deconvolve(
#'   same, times = times, wavelengths = wavelengths, shape = "gaussian"
#' )
#' @export
measure_dad_deconvolve <- function(
  data,
  ...,
  time_range = NULL,
  wavelength_range = NULL,
  noise_time_range = NULL,
  n_components = "auto",
  max_components = 4L,
  engine = c("native", "mocca2"),
  method = c("parametric", "mcr_als"),
  shape = c(
    "auto",
    "bemg",
    "emg",
    "fraser_suzuki",
    "ghvl",
    "bigaussian",
    "bigaussian_tailing",
    "gaussian"
  ),
  profile_refinement = c("none", "nonnegative"),
  unimodality = TRUE,
  response_wavelength = NULL,
  min_snr = 10,
  min_points = 5L,
  min_r2 = 0.9,
  min_improvement = 0.5,
  min_explained = 1e-4,
  max_spectral_cosine = 0.995,
  max_overlap = 0.05,
  max_noise_ratio = 1.1,
  max_area_shift = 0.1,
  r2_threshold = 0.995,
  max_iter = 300L,
  tol = 1e-6,
  seed = 1L
) {
  shape_given <- !missing(shape)
  engine <- rlang::arg_match(engine)
  method <- rlang::arg_match(method)
  shape <- rlang::arg_match(shape)
  profile_refinement <- rlang::arg_match(profile_refinement)
  .dad_check_combination(
    engine,
    method,
    if (method == "parametric" || shape_given) shape,
    profile_refinement
  )
  if (!identical(n_components, "auto")) {
    rlang::check_number_whole(n_components, min = 1)
    n_components <- as.integer(n_components)
  }
  rlang::check_number_whole(max_components, min = 1)
  rlang::check_bool(unimodality)
  rlang::check_number_decimal(
    response_wavelength,
    allow_null = TRUE,
    allow_infinite = FALSE
  )
  rlang::check_number_decimal(min_snr, min = 0)
  rlang::check_number_whole(min_points, min = 3)
  for (limit in c(
    "min_r2",
    "min_improvement",
    "min_explained",
    "max_spectral_cosine",
    "max_overlap",
    "max_area_shift",
    "r2_threshold"
  )) {
    rlang::check_number_decimal(get(limit), min = 0, max = 1, arg = limit)
  }
  rlang::check_number_decimal(max_noise_ratio, min = 1)
  rlang::check_number_whole(max_iter, min = 1)
  rlang::check_number_decimal(tol, min = 0, allow_infinite = FALSE)
  rlang::check_number_whole(seed, min = 0)

  signal <- .dad_as_signal(data, ...)
  cut <- .dad_cut_window(signal, time_range, wavelength_range, noise_time_range)
  parametric <- method == "parametric"
  settings <- list(
    time_range = time_range,
    wavelength_range = wavelength_range,
    noise_time_range = noise_time_range,
    n_components = n_components,
    max_components = as.integer(max_components),
    engine = engine,
    method = method,
    shape = if (parametric) shape else NA_character_,
    profile_refinement = profile_refinement,
    unimodality = if (parametric) NA else unimodality,
    response_wavelength = response_wavelength,
    min_snr = min_snr,
    min_points = as.integer(min_points),
    min_r2 = min_r2,
    min_improvement = min_improvement,
    min_explained = min_explained,
    max_spectral_cosine = max_spectral_cosine,
    max_overlap = max_overlap,
    max_noise_ratio = max_noise_ratio,
    max_area_shift = max_area_shift,
    r2_threshold = r2_threshold,
    max_iter = if (engine == "native") as.integer(max_iter) else NA_integer_,
    tol = if (engine == "native") tol else NA_real_,
    seed = if (engine == "mocca2") as.integer(seed) else NA_integer_
  )
  .dad_decompose_shapes(cut$signal, cut$noise_sd, settings)
}

.dad_check_combination <- function(
  engine,
  method,
  shape,
  refinement,
  call = rlang::caller_env()
) {
  table <- measure_dad_engines(check = FALSE)
  table <- table[table$engine == engine, ]
  if (!method %in% table$method) {
    cli::cli_abort(
      "Engine {.val {engine}} has no {.val {method}} method.",
      call = call
    )
  }
  table <- table[table$method == method, ]
  if (method == "mcr_als") {
    if (!is.null(shape)) {
      cli::cli_abort(
        "{.arg shape} only applies to {.code method = \"parametric\"}.",
        call = call
      )
    }
  } else if (!shape %in% c("auto", table$shape)) {
    cli::cli_abort(
      c(
        "Engine {.val {engine}} has no {.val {shape}} peak shape.",
        i = "Choose one of {.val {table$shape}}."
      ),
      call = call
    )
  }
  if (!refinement %in% table$profile_refinement[[1L]]) {
    cli::cli_abort(
      "{.code profile_refinement = \"{refinement}\"} does not apply to {.val {method}}, whose profiles have no peak shape.",
      call = call
    )
  }
}

.dad_statuses <- c(
  resolved = "components separated, and the count is supported",
  single_component = "one component explains the data",
  ambiguous_count = "UNRESOLVED: the number of components is ambiguous",
  unidentifiable = "UNRESOLVED: other splits would fit as well",
  not_converged = "UNRESOLVED: the fit did not converge",
  failed = "FAILED: no acceptable fit",
  saturation_limited = "NOT USABLE: saturated readings in the window",
  insufficient_support = "NOT USABLE: too little data to decompose"
)

.dad_usable_statuses <- c("resolved", "single_component")

.dad_engine_info <- function(settings) {
  versions <- c(measure = as.character(utils::packageVersion("measure")))
  version <- versions[["measure"]]
  if (settings$engine == "mocca2") {
    found <- .mocca2()$versions
    versions <- c(versions, found)
    version <- found[["mocca2"]]
  }
  list(
    name = settings$engine,
    version = version,
    method = settings$method,
    shape = settings$shape,
    profile_refinement = settings$profile_refinement,
    data_scaled_to = if (settings$engine == "mocca2") {
      .mocca2_scaled_max
    } else {
      NA_real_
    },
    versions = versions
  )
}

#' Run one engine for one count. An error becomes a failed candidate.
#' @noRd
.dad_fit_count <- function(signal, k, settings) {
  D <- signal$matrix
  refine <- settings$profile_refinement == "nonnegative"
  fit <- tryCatch(
    if (settings$engine == "mocca2") {
      .mocca2_fit(D, k, settings$shape, refine, settings$seed)
    } else if (settings$method == "parametric") {
      .dad_fit_parametric(
        D,
        signal$times,
        k,
        settings$shape,
        settings$max_iter,
        settings$tol,
        refine
      )
    } else {
      .dad_fit_mcr_als(
        D,
        signal$times,
        k,
        settings$unimodality,
        settings$max_iter,
        settings$tol
      )
    },
    error = function(e) .dad_candidate(k, error = conditionMessage(e))
  )
  if (is.null(fit$error) && !all(is.finite(fit$C), is.finite(fit$S))) {
    fit <- .dad_candidate(
      k,
      error = "The fit returned values that are not finite."
    )
  }
  .dad_standardize(fit, signal$times)
}

#' Order components by time and give every spectrum unit length
#' @noRd
.dad_standardize <- function(fit, times) {
  if (!is.null(fit$error)) {
    return(fit)
  }
  norms <- sqrt(rowSums(fit$S^2))
  live <- norms > 0
  fit$S[live, ] <- fit$S[live, , drop = FALSE] / norms[live]
  fit$C <- sweep(fit$C, 2L, norms, `*`)
  first <- order(times[apply(fit$C, 2L, which.max)])
  fit$C <- fit$C[, first, drop = FALSE]
  fit$S <- fit$S[first, , drop = FALSE]
  fit$params <- fit$params[first]
  fit$sse <- NULL
  fit
}

.dad_candidate_row <- function(fit, signal, noise_sd, settings) {
  D <- signal$matrix
  row <- list(
    n_components = fit$k,
    fitted = is.null(fit$error),
    converged = fit$converged,
    iterations = fit$iterations,
    sse = NA_real_,
    r_squared = NA_real_,
    rmse = NA_real_,
    noise_ratio = NA_real_,
    max_spectral_cosine = NA_real_,
    distinct_spectra = NA_integer_,
    min_relative_area = NA_real_,
    meets_r2_threshold = NA,
    message = paste(c(fit$error, fit$message), collapse = "; ")
  )
  if (row$fitted) {
    R <- D - fit$C %*% fit$S
    total <- sum((D - mean(D))^2)
    row$sse <- sum(R^2)
    row$r_squared <- if (total > 0) 1 - row$sse / total else NA_real_
    row$rmse <- sqrt(mean(R^2))
    scaled <- sweep(R, 2L, .dad_noise_floor(noise_sd, D), `/`)
    row$noise_ratio <- sqrt(mean(scaled^2))
    cosine <- .spectral_cosine_matrix(fit$S)
    if (fit$k > 1L) {
      row$max_spectral_cosine <- max(cosine[upper.tri(cosine)])
    }
    row$distinct_spectra <- .dad_count_groups(
      cosine > settings$max_spectral_cosine
    )
    areas <- colSums(fit$C) * rowSums(fit$S)
    row$min_relative_area <- if (sum(areas) > 0) {
      min(areas) / sum(areas)
    } else {
      0
    }
    row$meets_r2_threshold <- row$sse < (1 - settings$r2_threshold) * sum(D^2)
  }
  tibble::as_tibble(row)
}

#' Does a fit leave signal behind that is neither noise nor negligible?
#' @noRd
.dad_signal_left <- function(row) {
  isTRUE(row$noise_ratio > .dad_complete_fit) && !isTRUE(row$meets_r2_threshold)
}

.dad_count_groups <- function(linked) {
  left <- seq_len(nrow(linked))
  groups <- 0L
  while (length(left) > 0L) {
    group <- left[1L]
    repeat {
      grown <- left[colSums(linked[group, left, drop = FALSE]) > 0L]
      if (length(grown) <= length(group)) {
        break
      }
      group <- grown
    }
    left <- setdiff(left, group)
    groups <- groups + 1L
  }
  groups
}

#' Pairs with the same spectrum that also overlap in time
#' @noRd
.dad_inseparable <- function(fit, settings) {
  if (fit$k < 2L) {
    return(FALSE)
  }
  same <- .spectral_cosine_matrix(fit$S) > settings$max_spectral_cosine
  over <- .dad_profile_overlap(fit$C) > settings$max_overlap
  any((same & over)[upper.tri(same)])
}

#' Flat tops with no saturation mask: one reading repeated at the maximum
#' @noRd
.dad_looks_clipped <- function(signal) {
  D <- signal$raw$matrix
  unknown <- is.na(signal$saturated)
  if (!any(unknown) || is.null(D)) {
    return(FALSE)
  }
  rows <- signal$time_index
  cols <- unique(unlist(signal$wavelength_index))
  D <- D[rows, cols, drop = FALSE]
  tops <- apply(D, 2L, max)
  tall <- which(is.finite(tops) & tops >= 0.5 * max(tops) & tops > 0)
  any(vapply(
    tall,
    function(j) {
      runs <- rle(D[, j] == tops[j])
      any(runs$lengths[runs$values] >= 3L)
    },
    logical(1)
  ))
}

.dad_support <- function(D, noise_sd) {
  s <- svd(D, nu = 1L, nv = 1L)
  score <- abs(s$u[, 1L] * s$d[1L])
  noise <- sqrt(sum(s$v[, 1L]^2 * .dad_noise_floor(noise_sd, D)^2))
  list(
    snr = if (noise > 0) max(score) / noise else 0,
    points = sum(score >= 0.1 * max(score) & max(score) > 0)
  )
}

.dad_decompose <- function(
  signal,
  noise_sd,
  settings,
  call = rlang::caller_env()
) {
  info <- .dad_engine_info_or_abort(settings, call)
  D <- signal$matrix
  found <- new.env(parent = emptyenv())
  found$conditions <- list()
  note <- function(condition, detail, blocks = TRUE) {
    found$conditions[[length(found$conditions) + 1L]] <- tibble::tibble(
      condition = condition,
      blocks = blocks,
      detail = detail
    )
  }

  if (settings$engine == "mocca2") {
    if (!.dad_even_grid(signal$times)) {
      cli::cli_abort(
        c(
          "MOCCA2 needs evenly spaced scans.",
          i = "Use {.arg time_grid} in {.fn measure_dad_prepare}, or the native engine."
        ),
        call = call
      )
    }
    if (info$version != .mocca2_qualified) {
      note(
        "engine_version_not_checked",
        paste0(
          "MOCCA2 ",
          info$version,
          " was used; ",
          .mocca2_qualified,
          " is the version that was checked."
        ),
        blocks = FALSE
      )
    }
  }

  # --- What the data can support, before any fit -----------------------------
  support <- .dad_support(D, noise_sd)
  if (!isTRUE(support$snr >= settings$min_snr)) {
    note(
      "low_signal",
      paste0(
        "Signal-to-noise is ",
        signif(support$snr, 3),
        "; at least ",
        settings$min_snr,
        " is needed."
      )
    )
  }
  if (support$points < settings$min_points) {
    note(
      "too_few_points",
      paste0(
        support$points,
        " scans rise above a tenth of the peak; at least ",
        settings$min_points,
        " are needed."
      )
    )
  }
  saturated <- sum(signal$saturated, na.rm = TRUE)
  if (saturated > 0L) {
    note(
      "saturated",
      paste(
        saturated,
        "saturated readings at",
        sum(colSums(signal$saturated, na.rm = TRUE) > 0L),
        "of",
        ncol(D),
        "wavelengths."
      )
    )
  } else if (.dad_looks_clipped(signal)) {
    note(
      "possible_saturation",
      paste(
        "The same maximum repeats in neighboring scans and nobody declared",
        "saturation. If the detector did not saturate, prepare the run with",
        "`saturation_limit = Inf`."
      )
    )
  }
  if (anyNA(signal$saturated)) {
    note(
      "saturation_not_assessed",
      paste("Saturation is", .dad_saturation_text(signal$saturated)),
      blocks = FALSE
    )
  }

  purity <- .dad_purity(signal, noise_sd)
  rank <- .dad_rank(D, noise_sd)

  # --- Fit one count after another --------------------------------------------
  limit <- min(nrow(D) - 1L, ncol(D))
  automatic <- identical(settings$n_components, "auto")
  first <- if (automatic) 1L else settings$n_components
  last <- if (automatic) min(settings$max_components, limit) else first + 1L
  last <- min(last, limit)
  fits <- list()
  rows <- list()
  chosen <- first
  stuck <- FALSE
  energy <- sum(D^2)
  if (first > limit) {
    note(
      "too_many_components",
      paste0("At most ", limit, " components fit in this window.")
    )
  } else if (energy > 0) {
    for (k in seq.int(first, last)) {
      fits[[length(fits) + 1L]] <- fit <- .dad_fit_count(signal, k, settings)
      rows[[length(rows) + 1L]] <- row <- .dad_candidate_row(
        fit,
        signal,
        noise_sd,
        settings
      )
      if (k == first) {
        best <- row
        next
      }
      if (!row$fitted || !best$fitted) {
        break
      }
      drop <- best$sse - row$sse
      # Spectra that call for the component only need it to fit better than an
      # extra spectrum and shape would by chance.
      by_chance <- (ncol(D) + 5) / length(D)
      enough <- if (k <= rank$low) {
        best$noise_ratio^2 - row$noise_ratio^2 > 3 * by_chance
      } else {
        drop >= settings$min_improvement * best$sse &&
          drop >= settings$min_explained * energy
      }
      helps <- enough && drop > 0 && row$min_relative_area > 1e-4
      if (!helps) {
        # One more count, in case the optimizer got stuck at this one.
        if (stuck || !.dad_signal_left(best)) {
          break
        }
        stuck <- TRUE
        next
      }
      stuck <- FALSE
      best <- row
      chosen <- k
    }
  }
  none <- .dad_candidate_row(
    .dad_candidate(1L, error = "none"),
    signal,
    noise_sd,
    settings
  )[0L, ]
  candidates <- dplyr::bind_rows(c(list(none), rows))
  counts <- vapply(fits, `[[`, integer(1), "k")
  fit <- if (length(fits) > 0L) fits[[match(chosen, counts)]]

  # --- Does the evidence agree on one count? ----------------------------------
  supported <- if (!is.null(fit) && is.null(fit$error)) chosen else integer()
  if (length(supported) > 0L) {
    row <- candidates[match(chosen, counts), ]
    inseparable <- .dad_inseparable(fit, settings)
    distinct <- row$distinct_spectra
    if (chosen < rank$low) {
      supported <- seq.int(chosen, max(chosen, min(rank$low, limit)))
      note(
        "more_spectra_than_components",
        paste0(
          "The spectra call for ",
          rank$low,
          " distinct components, but the fit has ",
          chosen,
          "."
        )
      )
    } else if (!automatic && inseparable) {
      note(
        "collinear_spectra",
        paste0(
          "Overlapping components have nearly the same spectrum (cosine ",
          signif(row$max_spectral_cosine, 5),
          "), so the split rests on the peak shape alone."
        )
      )
    } else if (rank$low >= chosen && inseparable) {
      note(
        "collinear_spectra",
        paste0(
          "The data support ",
          chosen,
          " components, but overlapping ones have nearly the same spectrum",
          " (cosine ",
          signif(row$max_spectral_cosine, 5),
          ")."
        )
      )
    } else if (inseparable || distinct > rank$high) {
      supported <- seq.int(min(rank$low, chosen), chosen)
      # A count whose own fit is unacceptable is not a candidate.
      fits_well <- counts[which(candidates$r_squared >= settings$min_r2)]
      if (chosen %in% fits_well) {
        supported <- setdiff(supported, setdiff(counts, fits_well))
      }
      note(
        "count_not_settled",
        paste0(
          "The peak shape calls for ",
          chosen,
          " components, but the spectra show only ",
          rank$low,
          ". Extra components could share a spectrum, or one peak could have",
          " another shape."
        )
      )
    }
    if (!automatic && length(counts) > 1L && chosen > first) {
      supported <- sort(unique(c(first, supported)))
      note(
        "more_components_fit_better",
        paste(
          "One more component than requested removes most of the residual."
        )
      )
    }
    if (rank$high > max(distinct, rank$low)) {
      note(
        "possible_minor_component",
        paste0(
          "Up to ",
          rank$high,
          " spectrally distinct components are possible at this noise level."
        ),
        blocks = FALSE
      )
    }
    if (automatic && chosen < last && .dad_signal_left(row)) {
      supported <- sort(unique(c(supported, chosen + 1L)))
    }
    if (automatic && chosen == last && last < limit && row$noise_ratio > 1.5) {
      supported <- sort(unique(c(supported, chosen + 1L)))
      note(
        "component_limit_reached",
        paste0(
          "The fit still improved at ",
          chosen,
          " components, the most allowed by `max_components`."
        )
      )
    }
  }
  shown <- if (length(supported) > 1L) min(supported) else chosen
  # When only larger counts were fitted, show the smallest of those.
  if (length(counts) > 0L && !shown %in% counts) {
    shown <- min(counts)
  }
  fit <- if (length(fits) > 0L) fits[[match(shown, counts)]]
  candidates$supported <- candidates$n_components %in% supported
  candidates$shown <- candidates$n_components == shown

  .dad_build_result(
    signal = signal,
    noise_sd = noise_sd,
    fit = fit,
    fits = fits,
    candidates = candidates,
    supported = as.integer(supported),
    conditions = found$conditions,
    purity = purity,
    engine = info,
    settings = settings
  )
}

.dad_engine_info_or_abort <- function(settings, call) {
  if (settings$engine == "mocca2") {
    .mocca2(call)
  }
  .dad_engine_info(settings)
}

.dad_build_result <- function(
  signal,
  noise_sd,
  fit,
  fits,
  candidates,
  supported,
  conditions,
  purity,
  engine,
  settings
) {
  D <- signal$matrix
  found <- new.env(parent = emptyenv())
  found$conditions <- conditions
  note <- function(condition, detail, blocks = TRUE) {
    found$conditions[[length(found$conditions) + 1L]] <- tibble::tibble(
      condition = condition,
      blocks = blocks,
      detail = detail
    )
  }
  has_fit <- !is.null(fit) && is.null(fit$error)
  k <- if (has_fit) fit$k else 0L
  labels <- sprintf("C%d", seq_len(k))
  C <- if (has_fit) fit$C else matrix(0, nrow(D), 0L)
  S <- if (has_fit) fit$S else matrix(0, 0L, ncol(D))
  dimnames(C) <- list(NULL, if (k > 0L) labels)
  dimnames(S) <- list(
    if (k > 0L) labels,
    as.character(signal$wavelengths)
  )
  reconstruction <- unname(C %*% S)
  residuals <- D - reconstruction
  total <- sum((D - mean(D))^2)
  r_squared <- if (has_fit && total > 0) {
    1 - sum(residuals^2) / total
  } else {
    NA_real_
  }
  noise_ratio <- if (has_fit) {
    sqrt(mean(sweep(residuals, 2L, .dad_noise_floor(noise_sd, D), `/`)^2))
  } else {
    NA_real_
  }
  shape_free <- settings$method == "mcr_als" ||
    settings$profile_refinement == "nonnegative"
  components <- .dad_components(C, S, signal, noise_sd, fit, settings)
  open <- attr(components, "open")
  attr(components, "open") <- NULL

  if (!has_fit) {
    note(
      "fit_failed",
      paste0(
        "No fit was returned. ",
        fit$error %||% "The window has no signal."
      )
    )
  } else {
    if (!isTRUE(fit$converged)) {
      note("not_converged", paste0("Optimizer: ", toString(fit$message), "."))
    }
    if (!is.finite(r_squared) || r_squared < settings$min_r2) {
      note(
        "poor_fit",
        paste0(
          "The fit explains ",
          signif(100 * r_squared, 3),
          "% of the variance; at least ",
          100 * settings$min_r2,
          "% is needed."
        )
      )
    }
    if (any(components$relative_area < 1e-4) || any(components$snr < 3)) {
      note(
        "component_below_noise",
        "At least one component is no larger than the noise."
      )
    }
    thin <- components$n_points < settings$min_points
    if (any(thin)) {
      note(
        "component_too_few_points",
        paste0(
          "Too few scans rise above a tenth of ",
          toString(labels[thin]),
          "."
        )
      )
    }
    edge <- pmax(C[1L, ], C[nrow(C), ]) / pmax(apply(C, 2L, max), 1e-300)
    if (any(edge > 0.05)) {
      note(
        "peak_cut_off",
        paste0(
          toString(labels[edge > 0.05]),
          " is still at ",
          signif(100 * max(edge), 2),
          "% of its height at the edge of the window, so its area is",
          " incomplete."
        ),
        blocks = any(edge > 0.2)
      )
    }
    shift <- open$range
    loose <- shift > settings$max_area_shift
    if (any(loose)) {
      note(
        "area_depends_on_shape",
        paste0(
          "Without a peak shape, the area of ",
          toString(labels[loose]),
          " could move by up to ",
          signif(100 * max(shift), 2),
          "%. ",
          if (shape_free) {
            "This method assumes no shape."
          } else {
            "The split relies on the fitted shape."
          }
        ),
        blocks = shape_free
      )
    }
    fixed_spectra <- any(vapply(
      found$conditions,
      function(rows) "common_spectra" %in% rows$condition,
      logical(1)
    ))
    if (any(loose) && !shape_free && !fixed_spectra) {
      other <- .dad_other_split(
        D,
        signal$times,
        C,
        S,
        settings$shape,
        noise_sd,
        settings
      )
      if (!is.null(other)) {
        note(
          "another_split_fits",
          paste0(
            "The same peak shape fits equally well with other areas: ",
            toString(paste0(
              labels,
              " ",
              signif(100 * other / components$total_area, 3),
              "%"
            )),
            " of those shown."
          )
        )
      }
    }
    wide <- open$se
    wide[is.na(wide)] <- 0
    if (any(wide > settings$max_area_shift)) {
      note(
        "area_uncertain",
        paste0(
          "Twice the standard error of the area of ",
          toString(labels[wide > settings$max_area_shift]),
          " is up to ",
          signif(100 * max(wide), 2),
          "%."
        )
      )
    }
    if (shape_free) {
      # Without a shape, only the profile itself can show a second peak.
      noise <- sqrt(drop(S^2 %*% .dad_noise_floor(noise_sd, D)^2))
      humps <- vapply(
        seq_len(k),
        function(j) {
          limit <- max(0.02 * max(C[, j]), 6 * noise[j])
          nrow(.dad_find_maxima(signal$times, C[, j], limit)$maxima) > 1L
        },
        logical(1)
      )
      if (any(humps)) {
        note(
          "more_than_one_maximum",
          paste0(
            "The profile of ",
            toString(labels[humps]),
            " has more than one maximum, so it may hold several compounds with",
            " the same spectrum."
          )
        )
      }
    }
    left <- sum(residuals^2) / sum(D^2)
    row <- list(
      noise_ratio = noise_ratio,
      meets_r2_threshold = left < 1 - settings$r2_threshold
    )
    if (
      .dad_signal_left(row) ||
        (shape_free && noise_ratio > settings$max_noise_ratio)
    ) {
      note(
        "signal_left_over",
        paste0(
          "The residual is ",
          signif(noise_ratio, 3),
          " times the noise, so the components shown do not explain all of",
          " the signal."
        )
      )
    } else if (noise_ratio > 1.5) {
      note(
        "shape_misses_data",
        paste0(
          "The residual is ",
          signif(noise_ratio, 3),
          " times the noise, so the peak shape is not exact. The areas carry",
          " an error that `area_se` covers only in part."
        ),
        blocks = FALSE
      )
    }
  }

  conditions <- if (length(found$conditions) > 0L) {
    dplyr::distinct(dplyr::bind_rows(found$conditions))
  } else {
    tibble::tibble(
      condition = character(),
      blocks = logical(),
      detail = character()
    )
  }
  status <- .dad_status(conditions, k)
  usable <- status %in% .dad_usable_statuses
  components <- tibble::add_column(
    components,
    usable = rep(usable, k),
    .after = "component_id"
  )
  whole <- rowSums(S)
  areas <- vapply(
    seq_len(k),
    function(j) .trapezoid(signal$times, C[, j]),
    numeric(1)
  )

  structure(
    list(
      status = status,
      usable = usable,
      conditions = conditions,
      n_components = k,
      supported_counts = supported,
      candidates = candidates,
      components = components,
      profiles = C,
      spectra = S,
      wavelength_areas = areas * S,
      reconstruction = reconstruction,
      residuals = residuals,
      r_squared = r_squared,
      rmse = if (has_fit) sqrt(mean(residuals^2)) else NA_real_,
      noise_ratio = noise_ratio,
      spectral_cosine = .dad_name_square(.spectral_cosine_matrix(S), labels),
      profile_overlap = .dad_name_square(.dad_profile_overlap(C), labels),
      purity = purity,
      ms_evidence = .dad_ms_evidence(components, signal),
      times = signal$times,
      wavelengths = signal$wavelengths,
      units = signal$units,
      signal = signal,
      candidate_fits = fits,
      engine = engine,
      settings = settings,
      shape_comparison = NULL,
      caveat = paste(
        "Components are terms in a model, not identified compounds. High",
        "explained variance and spectral homogeneity do not prove chemical",
        "purity or a unique split."
      )
    ),
    class = "measure_dad_deconvolution"
  )
}

.dad_name_square <- function(m, labels) {
  if (length(labels) == 0L) {
    return(matrix(0, 0L, 0L))
  }
  dimnames(m) <- list(labels, labels)
  m
}

#' The most serious blocking condition decides the status
#' @noRd
.dad_status <- function(conditions, k) {
  # From the most serious to the least.
  blocking <- list(
    fit_failed = "failed",
    too_many_components = "failed",
    low_signal = "insufficient_support",
    too_few_points = "insufficient_support",
    component_too_few_points = "insufficient_support",
    peak_cut_off = "insufficient_support",
    saturated = "saturation_limited",
    possible_saturation = "saturation_limited",
    poor_fit = "failed",
    not_converged = "not_converged",
    more_spectra_than_components = "ambiguous_count",
    count_not_settled = "ambiguous_count",
    more_components_fit_better = "ambiguous_count",
    component_limit_reached = "ambiguous_count",
    more_than_one_maximum = "ambiguous_count",
    signal_left_over = "ambiguous_count",
    component_below_noise = "ambiguous_count",
    not_the_supported_count = "ambiguous_count",
    collinear_spectra = "unidentifiable",
    area_depends_on_shape = "unidentifiable",
    another_split_fits = "unidentifiable",
    shapes_disagree = "unidentifiable",
    area_uncertain = "unidentifiable"
  )
  hit <- names(blocking) %in% conditions$condition[conditions$blocks]
  if (any(hit)) {
    blocking[[which(hit)[1L]]]
  } else if (k == 1L) {
    "single_component"
  } else {
    "resolved"
  }
}

.dad_components <- function(C, S, signal, noise_sd, fit, settings) {
  k <- ncol(C)
  times <- signal$times
  waves <- signal$wavelengths
  n_t <- length(times)
  noise <- .dad_noise_floor(noise_sd, signal$matrix)
  if (k == 0L) {
    empty <- double()
    return(tibble::tibble(
      component_id = character(),
      apex_time = empty,
      response_wavelength = empty,
      height = empty,
      area = empty,
      total_area = empty,
      relative_area = empty,
      area_low = empty,
      area_high = empty,
      area_se = empty,
      fwhm = empty,
      asymmetry = empty,
      max_wavelength = empty,
      apex_share = empty,
      snr = empty,
      n_points = integer(),
      raw_apex_row = integer(),
      raw_first_row = integer(),
      raw_last_row = integer(),
      model_shape = character(),
      params = list()
    ))
  }
  profile_area <- vapply(
    seq_len(k),
    function(j) .trapezoid(times, C[, j]),
    numeric(1)
  )
  top <- apply(C, 2L, which.max)
  largest <- apply(S, 1L, which.max)
  at <- if (is.null(settings$response_wavelength)) {
    largest
  } else {
    wanted <- settings$response_wavelength
    near <- which.min(abs(waves - wanted))
    step <- if (length(waves) > 1L) max(diff(waves)) else 0
    if (abs(waves[near] - wanted) > max(step, 1e-9)) {
      cli::cli_abort(
        "{.arg response_wavelength} ({wanted}) is outside the analyzed wavelengths.",
        call = rlang::caller_env(5)
      )
    }
    rep(near, k)
  }
  response <- S[cbind(seq_len(k), at)]
  shape <- lapply(seq_len(k), function(j) .dad_peak_shape(times, C[, j]))
  get <- function(name) vapply(shape, `[[`, numeric(1), name)
  total <- profile_area * rowSums(S)
  find_range <- function(response) {
    .dad_area_range(
      C,
      S,
      profile_area,
      response,
      noise_sd,
      settings$max_overlap
    )
  }
  find_se <- if (is.null(fit$params) && settings$engine == "native") {
    function(...) rep(NA_real_, k)
  } else if (settings$profile_refinement == "nonnegative") {
    function(...) rep(NA_real_, k)
  } else {
    residual <- signal$matrix - C %*% S
    change <- .dad_profile_changes(C, times, settings$shape, fit$params)
    sigma <- sqrt(mean(residual^2) * .dad_residual_inflation(residual))
    function(response, n_channels) {
      weights <- .trapezoid_weights(times)
      .dad_area_se(C, S, change, weights, sigma, response, n_channels)
    }
  }
  reported <- .dad_response_at(S, at)
  range <- find_range(reported)
  # The split is judged on the whole area. One channel can be open only because
  # the component hardly absorbs there.
  summed <- .dad_response_at(S)
  whole <- find_range(summed)
  open <- list(
    range = pmax(whole$high - total, total - whole$low) / pmax(total, 1e-300),
    se = 2 * find_se(summed, ncol(S)) / pmax(total, 1e-300)
  )
  at_apex <- vapply(
    seq_len(k),
    function(j) {
      here <- C[top[j], ] * rowSums(S)
      if (sum(here) > 0) here[j] / sum(here) else NA_real_
    },
    numeric(1)
  )
  out <- tibble::tibble(
    component_id = paste0("C", seq_len(k)),
    apex_time = get("apex"),
    response_wavelength = waves[at],
    height = get("height") * response,
    area = profile_area * response,
    total_area = total,
    relative_area = if (sum(total) > 0) total / sum(total) else rep(0, k),
    area_low = range$low,
    area_high = range$high,
    area_se = find_se(reported, 1),
    fwhm = get("fwhm"),
    asymmetry = get("asymmetry"),
    max_wavelength = waves[largest],
    apex_share = at_apex,
    snr = unname(apply(C, 2L, max)) / sqrt(drop(S^2 %*% noise^2)),
    n_points = vapply(
      seq_len(k),
      function(j) sum(C[, j] >= 0.1 * max(C[, j]) & max(C[, j]) > 0),
      integer(1)
    ),
    raw_apex_row = signal$time_index[top],
    raw_first_row = rep(signal$time_index[1L], k),
    raw_last_row = rep(signal$time_index[n_t], k),
    model_shape = rep(
      if (is.null(fit$params) && settings$engine == "native") {
        "none"
      } else if (settings$profile_refinement == "nonnegative") {
        "none"
      } else {
        settings$shape
      },
      k
    ),
    params = fit$params %||% rep(list(NULL), k)
  )
  attr(out, "open") <- open
  out
}

#' Apex from a parabola through the top three scans; widths by interpolation
#' @noRd
.dad_peak_shape <- function(times, y) {
  n <- length(y)
  i <- which.max(y)
  apex <- times[i]
  height <- y[i]
  if (i > 1L && i < n && height > 0) {
    x <- times[(i - 1L):(i + 1L)] - times[i]
    v <- y[(i - 1L):(i + 1L)]
    fit <- solve(cbind(1, x, x^2), v)
    if (fit[3L] < 0) {
      shift <- -fit[2L] / (2 * fit[3L])
      if (abs(shift) <= max(abs(x))) {
        apex <- times[i] + shift
        height <- fit[1L] + fit[2L] * shift + fit[3L] * shift^2
      }
    }
  }
  cross <- function(level) {
    c(
      .find_crossing(times[1:i], y[1:i], level * height, "left"),
      .find_crossing(times[i:n], y[i:n], level * height, "right")
    )
  }
  half <- if (height > 0) cross(0.5) else c(NA_real_, NA_real_)
  tenth <- if (height > 0) cross(0.1) else c(NA_real_, NA_real_)
  list(
    apex = apex,
    height = height,
    fwhm = half[2L] - half[1L],
    asymmetry = (tenth[2L] - apex) / (apex - tenth[1L])
  )
}

#' Definitions and units of the component columns
#' @noRd
.dad_descriptors <- function(units) {
  unit <- function(name) {
    if (is.na(units[[name]])) paste(name, "unit") else units[[name]]
  }
  time <- unit("time")
  value <- unit("value")
  product <- paste0(value, "*", time)
  tibble::tribble(
    ~descriptor           , ~unit              , ~definition                                                                                ,
    "component_id"        , "label"            , "Name of the component, in order of time; not a compound"                                  ,
    "usable"              , "logical"          , "Can the values be used? Same as `usable` of the whole result"                             ,
    "apex_time"           , time               , "Time of the largest profile value, from a parabola through the top three scans"           ,
    "response_wavelength" , unit("wavelength") , "Wavelength at which height and area are reported"                                         ,
    "height"              , value              , "Fitted signal of the component at its apex and the response wavelength"                   ,
    "area"                , product            , "Trapezoidal area of the fitted profile inside the window, at the response wavelength"     ,
    "total_area"          , product            , "The same area added up over every analyzed wavelength channel"                            ,
    "relative_area"       , "fraction"         , "total_area divided by the sum over components; not a mole or mass fraction"               ,
    "area_low"            , product            , "Smallest area when only non-negative profiles and spectra are required"                   ,
    "area_high"           , product            , "Largest area when only non-negative profiles and spectra are required"                    ,
    "area_se"             , product            , "Standard error of area with the fitted peak shape, widened for misfit"                    ,
    "fwhm"                , time               , "Full width of the profile at half of its height"                                          ,
    "asymmetry"           , "ratio"            , "Back half-width divided by front half-width at a tenth of the height; above 1 is tailing" ,
    "max_wavelength"      , unit("wavelength") , "Analyzed wavelength with the largest value in the component spectrum"                     ,
    "apex_share"          , "fraction"         , "Algorithmic purity: share of the fitted signal at the apex that belongs to the component" ,
    "snr"                 , "ratio"            , "Profile height divided by the noise after projection on the component spectrum"           ,
    "n_points"            , "scans"            , "Scans in which the profile is at least a tenth of its height"                             ,
    "raw_apex_row"        , "row"              , "Row of the raw array at the apex, or the nearest one after resampling"                    ,
    "raw_first_row"       , "row"              , "First row of the raw array in the window"                                                 ,
    "raw_last_row"        , "row"              , "Last row of the raw array in the window"                                                  ,
    "model_shape"         , "label"            , "Fitted peak shape; missing when the profile has no shape"                                 ,
    "params"              , "list"             , "Fitted parameters of the peak shape in the units of time and value"
  )
}

#' MS scan nearest each apex, on the DAD clock
#' @noRd
.dad_ms_evidence <- function(components, signal) {
  scans <- signal$scans
  if (is.null(scans) || nrow(components) == 0L) {
    return(NULL)
  }
  seconds <- c(s = 1, min = 60)
  convert <- function(value, from) {
    unname(value * seconds[from] / seconds[signal$units[["time"]]])
  }
  time <- convert(scans$retention_time, scans$time_unit)
  shift <- convert(scans$detector_offset, scans$detector_offset_unit) -
    convert(scans$dad_offset, scans$dad_offset_unit)
  known <- !is.na(shift)
  time <- time - ifelse(known, shift, 0)
  usable <- which(is.finite(time))
  if (length(usable) == 0L) {
    return(NULL)
  }
  key <- paste(
    scans$stream_id,
    scans$ms_level,
    scans$polarity,
    sep = "\r"
  )
  groups <- split(usable, key[usable])
  dplyr::bind_rows(lapply(seq_len(nrow(components)), function(i) {
    apex <- components$apex_time[i]
    width <- components$fwhm[i]
    dplyr::bind_rows(lapply(unname(groups), function(rows) {
      hit <- rows[which.min(abs(time[rows] - apex))]
      tibble::tibble(
        component_id = components$component_id[i],
        stream_id = scans$stream_id[hit],
        scan_id = scans$scan_id[hit],
        scan_index = scans$scan_index[hit],
        ms_level = scans$ms_level[hit],
        polarity = scans$polarity[hit],
        scan_time = time[hit],
        delta = time[hit] - apex,
        within_peak = isTRUE(abs(time[hit] - apex) <= width / 2),
        offset_known = known[hit],
        ms_spectrum = list(tibble::tibble(
          mz = as.double(scans$.measures[[hit]]$location),
          intensity = as.double(scans$.measures[[hit]]$value)
        ))
      )
    }))
  }))
}

#' View another component count from a DAD decomposition
#'
#' When the count is ambiguous, [measure_dad_deconvolve()] shows the smallest
#' supported one. This function shows another count that was fitted, without
#' fitting again.
#'
#' @param x A result of [measure_dad_deconvolve()].
#' @param n_components A count in `x$candidates`.
#'
#' @return A `measure_dad_deconvolution` for that count. Choosing a count does
#'   not settle it: an ambiguous result stays ambiguous, and a count the data do
#'   not support is marked that way.
#' @family dad-analysis
#' @examples
#' times <- seq(0, 4, by = 0.02)
#' wavelengths <- seq(220, 320, by = 4)
#' pair <- exp(-0.5 * ((times - 1.9) / 0.1)^2) +
#'   exp(-0.5 * ((times - 2.2) / 0.1)^2)
#' x <- measure_dad_deconvolve(
#'   outer(pair, dnorm(wavelengths, 260, 15)),
#'   times = times, wavelengths = wavelengths, shape = "gaussian"
#' )
#' x$candidates[c("n_components", "r_squared", "supported", "shown")]
#' measure_dad_candidate(x, 2)$components[c("apex_time", "relative_area")]
#' @export
measure_dad_candidate <- function(x, n_components) {
  .dad_check_result(x)
  counts <- vapply(x$candidate_fits, `[[`, integer(1), "k")
  at <- match(n_components, counts)
  if (length(at) != 1L || is.na(at)) {
    cli::cli_abort(
      "{.arg n_components} must be one of the fitted counts: {counts}."
    )
  }
  extra <- if (!n_components %in% x$supported_counts) {
    tibble::tibble(
      condition = "not_the_supported_count",
      blocks = TRUE,
      detail = paste0(
        "The data support ",
        .dad_count_text(x$supported_counts),
        ", not ",
        n_components,
        "."
      )
    )
  }
  x$candidates$shown <- x$candidates$n_components == n_components
  .dad_rebuild(x, x$candidate_fits[[at]], extra)
}

#' Build a result for another fit of the same window
#'
#' Conditions about the data stay. Those about the earlier fit are worked out
#' again.
#' @noRd
.dad_rebuild <- function(x, fit, extra = NULL) {
  about_the_fit <- c(
    "fit_failed",
    "not_converged",
    "poor_fit",
    "component_below_noise",
    "component_too_few_points",
    "peak_cut_off",
    "area_depends_on_shape",
    "another_split_fits",
    "area_uncertain",
    "more_than_one_maximum",
    "signal_left_over",
    "shape_misses_data",
    "common_spectra",
    "not_the_supported_count"
  )
  fixed <- if (!is.null(fit$common_spectra)) {
    tibble::tibble(
      condition = "common_spectra",
      blocks = FALSE,
      detail = paste0(
        "Spectra were fixed to the common ones of revision ",
        fit$common_spectra,
        "."
      )
    )
  }
  kept <- x$conditions[!x$conditions$condition %in% about_the_fit, ]
  conditions <- Filter(
    function(rows) !is.null(rows) && nrow(rows) > 0L,
    list(kept, extra, fixed)
  )
  out <- .dad_build_result(
    signal = x$signal,
    noise_sd = unname(x$purity$noise_sd),
    fit = fit,
    fits = x$candidate_fits,
    candidates = x$candidates,
    supported = x$supported_counts,
    conditions = conditions,
    purity = x$purity,
    engine = x$engine,
    settings = x$settings
  )
  out["shape_comparison"] <- list(x$shape_comparison)
  out
}

.dad_check_result <- function(x, arg = "x", call = rlang::caller_env()) {
  if (!inherits(x, "measure_dad_deconvolution")) {
    cli::cli_abort(
      "{.arg {arg}} must come from {.fn measure_dad_deconvolve}.",
      call = call
    )
  }
}

.dad_count_text <- function(counts) {
  if (length(counts) == 0L) {
    "no count"
  } else {
    paste(counts, collapse = " or ")
  }
}

.dad_engine_text <- function(engine) {
  paste0(
    engine$name,
    " ",
    engine$version,
    ", ",
    engine$method,
    if (!is.na(engine$shape)) paste0(" (", engine$shape, ")"),
    if (engine$profile_refinement == "nonnegative") {
      ", profiles refined without the shape"
    }
  )
}

#' @export
print.measure_dad_deconvolution <- function(x, ...) {
  cat("<measure_dad_deconvolution>\n")
  cat("  Status:      ", x$status, "\n", sep = "")
  cat("               ", .dad_statuses[[x$status]], "\n", sep = "")
  cat("  Engine:      ", .dad_engine_text(x$engine), "\n", sep = "")
  cat(
    "  Components:  ",
    x$n_components,
    " shown; the data support ",
    .dad_count_text(x$supported_counts),
    "\n",
    sep = ""
  )
  if (x$n_components > 0L) {
    cat(
      "  Fit:         residual ",
      signif(x$noise_ratio, 3),
      " times the noise, R2 ",
      format(x$r_squared, digits = 5),
      " (not proof of purity)\n",
      sep = ""
    )
  }
  for (blocks in c(TRUE, FALSE)) {
    rows <- x$conditions[x$conditions$blocks == blocks, ]
    if (nrow(rows) > 0L) {
      cat(if (blocks) "  Problems:\n" else "  Notes:\n")
      cat(
        unlist(lapply(
          paste0(rows$condition, ": ", rows$detail),
          strwrap,
          width = 76,
          initial = "  * ",
          prefix = "    "
        )),
        sep = "\n"
      )
    }
  }
  if (nrow(x$candidates) > 1L && length(x$supported_counts) != 1L) {
    cat("  Counts compared:\n")
    print(x$candidates[c(
      "n_components",
      "supported",
      "converged",
      "r_squared",
      "noise_ratio",
      "max_spectral_cosine"
    )])
  }
  if (x$n_components > 0L) {
    if (!x$usable) {
      cat("  These component values are not usable as results:\n")
    }
    print(x$components[c(
      "component_id",
      "apex_time",
      "response_wavelength",
      "height",
      "area",
      "area_low",
      "area_high",
      "area_se"
    )])
    cat("  Components are terms in a model, not identified compounds.\n")
  }
  invisible(x)
}

#' @export
summary.measure_dad_deconvolution <- function(object, ...) {
  list(
    status = object$status,
    usable = object$usable,
    meaning = .dad_statuses[[object$status]],
    conditions = object$conditions,
    n_components = object$n_components,
    supported_counts = object$supported_counts,
    candidates = object$candidates,
    components = object$components[
      setdiff(names(object$components), "params")
    ],
    r_squared = object$r_squared,
    noise_ratio = object$noise_ratio,
    engine = object$engine,
    settings = object$settings,
    caveat = object$caveat
  )
}

#' @export
tidy.measure_dad_deconvolution <- function(
  x,
  type = c(
    "components",
    "profiles",
    "spectra",
    "candidates",
    "conditions",
    "descriptors"
  ),
  ...
) {
  type <- rlang::arg_match(type)
  ids <- x$components$component_id
  switch(
    type,
    components = x$components,
    candidates = x$candidates,
    conditions = x$conditions,
    descriptors = .dad_descriptors(x$units),
    profiles = tibble::tibble(
      component_id = rep(ids, each = length(x$times)),
      time = rep(x$times, times = length(ids)),
      intensity = as.vector(x$profiles)
    ),
    spectra = tibble::tibble(
      component_id = rep(ids, each = length(x$wavelengths)),
      wavelength = rep(x$wavelengths, times = length(ids)),
      absorbance = as.vector(t(x$spectra))
    )
  )
}
