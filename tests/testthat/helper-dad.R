# Simulated DAD runs with known truth. Times in minutes, wavelengths in nm.

dad_times <- function() seq(0, 6, by = 0.025)
dad_waves <- function() seq(220, 340, by = 4)
dad_band <- function(center, width = 14) {
  exp(-0.5 * ((dad_waves() - center) / width)^2)
}
dad_gauss <- function(center, width = 0.1) {
  exp(-0.5 * ((dad_times() - center) / width)^2)
}
dad_noise <- function(sd = 1e-3, seed = 1) {
  n <- length(dad_times()) * length(dad_waves())
  withr::with_seed(seed, matrix(stats::rnorm(n, sd = sd), length(dad_times())))
}

# Two Gaussian peaks. `same` gives both the same spectrum.
dad_pair <- function(
  first = 1,
  second = 0.6,
  gap = 0.3,
  same = FALSE,
  shift = 0,
  sd = 1e-3,
  seed = 1
) {
  s1 <- dad_band(250)
  s2 <- if (same) s1 else dad_band(290)
  outer(first * dad_gauss(3 + shift), s1) +
    outer(second * dad_gauss(3 + shift + gap), s2) +
    dad_noise(sd, seed)
}
dad_prepare <- function(data, ...) {
  measure_dad_prepare(
    data,
    dad_times(),
    dad_waves(),
    ...,
    units = c(time = "min", wavelength = "nm", value = "mAU")
  )
}
dad_fit <- function(data, ..., shape = "gaussian", time_range = c(2, 4.5)) {
  signal <- if (is.matrix(data)) dad_prepare(data) else data
  measure_dad_deconvolve(signal, shape = shape, time_range = time_range, ...)
}

dad_acquisition <- function(
  data,
  saturated = NULL,
  offsets = NULL,
  scan_times = c(2.9, 3, 3.1)
) {
  grid <- expand.grid(time = dad_times(), wavelength = dad_waves())
  record <- measure_record(
    samples = tibble::tibble(sample_id = "sample"),
    injections = tibble::tibble(injection_id = "inj", sample_id = "sample"),
    channels = tibble::tibble(channel_id = c("ms", "dad")),
    sources = tibble::tibble(
      source_id = c("raw-ms", "raw-dad"),
      source_sha256 = c(strrep("a", 64), strrep("b", 64))
    )
  )
  out <- measure_acquisition(
    record,
    streams = tibble::tibble(
      stream_id = c("ms-stream", "dad-stream"),
      injection_id = "inj",
      channel_id = c("ms", "dad"),
      kind = c("ms", "nd"),
      source_id = c("raw-ms", "raw-dad"),
      time_unit = c("min", NA),
      mz_unit = c("m/z", NA),
      value_unit = c(NA, "mAU")
    ),
    scans = tibble::tibble(
      scan_id = paste0("scan-", seq_along(scan_times)),
      stream_id = "ms-stream",
      scan_index = seq_along(scan_times),
      scan_status = "acquired",
      retention_time = scan_times,
      polarity = "positive",
      ms_level = 1L,
      spectrum_type = "centroid",
      .measures = lapply(seq_along(scan_times), function(i) {
        new_measure_tbl(location = c(100, 100 + i), value = c(1, 10 * i))
      })
    ),
    arrays = tibble::tibble(
      array_id = "array-1",
      stream_id = "dad-stream",
      .measures = list(new_measure_nd_tbl(
        location_1 = grid$time,
        location_2 = grid$wavelength,
        value = as.vector(data),
        dim_names = c("time", "wavelength"),
        dim_units = c("min", "nm")
      )),
      .saturated = list(saturated %||% rep(NA, nrow(grid)))
    )
  )
  if (!is.null(offsets)) {
    context <- tibble::tibble(
      stream_id = c("ms-stream", "dad-stream"),
      detector_offset = offsets,
      detector_offset_unit = "min"
    )
    out <- measure_set_ms_metadata(out, measure_ms_metadata(context))
  }
  out
}

# A missing backend skips locally. CI sets MEASURE_REQUIRE_MOCCA2, so a broken
# installation fails there instead of passing by skipping.
skip_if_no_mocca2 <- function() {
  if (identical(Sys.getenv("MEASURE_REQUIRE_MOCCA2"), "true")) {
    return(invisible())
  }
  testthat::skip_if_not_installed("reticulate")
  testthat::skip_if_not(.mocca2_available(), "MOCCA2 is not installed")
}
