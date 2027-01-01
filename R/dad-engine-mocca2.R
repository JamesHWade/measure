# ==============================================================================
# Optional MOCCA2 backend, and the capabilities of both engines
# ==============================================================================

# The version whose source and results were checked. See
# inst/specs/dad-backend-boundary-v1.md.
.mocca2_qualified <- "0.1.18"

#' Compare the engines that can decompose a DAD run
#'
#' Lists what each engine supports. [measure_dad_deconvolve()] rejects any
#' combination that is not listed here.
#'
#' @param check Look for MOCCA2 in the active Python environment? This can start
#'   Python. With `FALSE`, `available` is `NA` for MOCCA2.
#'
#' @details
#' MOCCA2 is an open-source Python package (MIT license) from Oboril and
#' co-workers. To install the version that was checked:
#'
#' ```r
#' reticulate::py_require("mocca2==0.1.18", python_version = ">=3.10")
#' ```
#'
#' measure works without Python. Another MOCCA2 version runs, but every result
#' from it carries the condition `"engine_version_not_checked"`.
#'
#' MOCCA2 stops when the mean squared residual changes by less than 1e-10 in the
#' units of the signal. To make the fit independent of those units, measure
#' scales each window to a maximum of 1000 for MOCCA2 and scales the result back.
#' `engine$data_scaled_to` in a result records this.
#'
#' Both engines keep spectra non-negative. They differ in what the elution
#' profiles may do:
#'
#' * `"none"` keeps the fitted peak shape.
#' * `"nonnegative"` drops the shape after the fit. It solves for non-negative
#'   profiles with the spectra fixed, then for the spectra. MOCCA2 calls this
#'   `relaxe_concs`. It always does both parts together, so an unconstrained
#'   shape with signed profiles is not available.
#'
#' @return A tibble with one row per engine, method and peak shape:
#'   `engine`, `method`, `shape`, `profile_refinement` (a list of the allowed
#'   values), `max_components`, `time_grid`, `stopping`, `version` and
#'   `available`.
#' @family dad-analysis
#' @examples
#' measure_dad_engines(check = FALSE)
#' @export
measure_dad_engines <- function(check = FALSE) {
  rlang::check_bool(check)
  native <- as.character(utils::packageVersion("measure"))
  installed <- if (check) .mocca2_version()
  refinements <- c("none", "nonnegative")
  dplyr::bind_rows(
    tibble::tibble(
      engine = "native",
      method = "parametric",
      shape = .dad_native_shapes,
      profile_refinement = list(refinements),
      max_components = "scans - 1, and no more than wavelengths",
      time_grid = "any increasing grid",
      stopping = "L-BFGS-B, relative change below `tol` or `max_iter` gradients",
      version = native,
      available = TRUE
    ),
    tibble::tibble(
      engine = "native",
      method = "mcr_als",
      shape = NA_character_,
      profile_refinement = list("none"),
      max_components = "scans - 1, and no more than wavelengths",
      time_grid = "any increasing grid",
      stopping = "relative change below `tol` or `max_iter` iterations",
      version = native,
      available = TRUE
    ),
    tibble::tibble(
      engine = "mocca2",
      method = "parametric",
      shape = names(.mocca2_models),
      profile_refinement = list(refinements),
      max_components = "scans - 1, and no more than wavelengths",
      time_grid = "even steps, at least 5 scans",
      stopping = "L-BFGS-B fixed by MOCCA2: tol 1e-10, maxls 100",
      version = if (check) installed %||% NA_character_ else .mocca2_qualified,
      available = if (check) !is.null(installed) else NA
    )
  )
}

.mocca2_models <- c(
  bemg = "Bemg",
  fraser_suzuki = "FraserSuzuki",
  bigaussian = "BiGaussian",
  bigaussian_tailing = "BiGaussianTailing"
)

.mocca2_available <- function() {
  if (!is.null(.measure_py$mocca2)) {
    return(TRUE)
  }
  rlang::is_installed("reticulate") &&
    tryCatch(
      reticulate::py_module_available("mocca2"),
      error = function(e) FALSE
    )
}

.mocca2_version <- function() {
  if (!.mocca2_available()) {
    return(NULL)
  }
  tryCatch(.mocca2()$versions[["mocca2"]], error = function(e) NULL)
}

#' Load the bridge once, and say how to install MOCCA2 when it is missing
#' @noRd
.mocca2 <- function(call = rlang::caller_env()) {
  if (!is.null(.measure_py$mocca2)) {
    return(.measure_py$mocca2)
  }
  if (!.mocca2_available()) {
    cli::cli_abort(
      c(
        "The optional Python package {.pkg mocca2} is not available.",
        i = "Install it with {.code reticulate::py_require(\"mocca2=={(.mocca2_qualified)}\", python_version = \">=3.10\")}.",
        i = "Or use {.code engine = \"native\"}, which needs no Python."
      ),
      class = "measure_dad_engine_unavailable",
      call = call
    )
  }
  bridge <- tryCatch(
    reticulate::import_from_path(
      "measure_mocca2",
      path = system.file("python", package = "measure", mustWork = TRUE),
      delay_load = FALSE
    ),
    error = function(e) {
      cli::cli_abort(
        "{.pkg mocca2} is installed but could not be loaded.",
        class = "measure_dad_engine_unavailable",
        parent = e,
        call = call
      )
    }
  )
  .measure_py$mocca2 <- list(
    bridge = bridge,
    versions = c(
      unlist(bridge$versions()),
      python = as.character(reticulate::py_version(patch = TRUE))
    )
  )
  .measure_py$mocca2
}

# MOCCA2 stops on the absolute change of the mean squared residual (1e-10), so
# the same peaks in other units would get another fit. Values near 1 stop
# early, and raw counts take minutes. Every array is scaled to this maximum.
.mocca2_scaled_max <- 1000

.mocca2_scale <- function(D) {
  largest <- max(abs(D))
  if (largest > 0) .mocca2_scaled_max / largest else 1
}

.dad_even_grid <- function(times) {
  step <- diff(times)
  max(abs(step - mean(step))) <= 0.01 * mean(step)
}

.mocca2_fit <- function(D, k, shape, refine, seed, call = rlang::caller_env()) {
  loaded <- .mocca2(call)
  scale <- .mocca2_scale(D)
  out <- loaded$bridge$deconvolve(
    D * scale,
    as.integer(k),
    shape,
    refine,
    as.integer(seed)
  )
  .mocca2_candidate(out, k, scale)
}

.mocca2_candidate <- function(out, k, scale) {
  C <- matrix(as.double(out$profiles), ncol = k) / scale
  S <- matrix(as.double(out$spectra), nrow = k)
  if (!all(is.finite(C)) || !all(is.finite(S))) {
    cli::cli_abort("MOCCA2 returned values that are not finite.")
  }
  converged <- isTRUE(out$converged)
  messages <- as.character(unlist(out$messages))
  .dad_candidate(
    k,
    C,
    S,
    converged = converged,
    message = if (length(messages) > 0L) messages else "no warnings"
  )
}

.mocca2_refit <- function(D, S, C, shape, call = rlang::caller_env()) {
  loaded <- .mocca2(call)
  scale <- .mocca2_scale(D)
  out <- loaded$bridge$refit(D * scale, S, C * scale, shape)
  .mocca2_candidate(out, nrow(S), scale)
}

.mocca2_baseline <- function(
  mat,
  method,
  lambda,
  p,
  call = rlang::caller_env()
) {
  loaded <- .mocca2(call)
  out <- loaded$bridge$baseline(mat, sub("^als$", "asls", method), lambda, p)
  values <- matrix(as.double(out$baseline), nrow(mat), ncol(mat))
  if (!all(is.finite(values))) {
    cli::cli_abort(
      "MOCCA2 returned a baseline that is not finite.",
      call = call
    )
  }
  list(
    baseline = values,
    version = loaded$versions[["mocca2"]],
    messages = as.character(unlist(out$messages))
  )
}

.mocca2_peaks <- function(trace, settings, call = rlang::caller_env()) {
  loaded <- .mocca2(call)
  out <- loaded$bridge$peaks(as.double(trace), settings)
  one_based <- function(v) as.integer(unlist(v)) + 1L
  list(
    left = one_based(out$left),
    right = one_based(out$right),
    maxima = lapply(out$maxima, one_based),
    detected = one_based(out$detected),
    version = loaded$versions[["mocca2"]]
  )
}
