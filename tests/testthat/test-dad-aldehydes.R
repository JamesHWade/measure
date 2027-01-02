# Measured runs of three aldehydes, with pure standards and blanks.
aldehyde_runs <- function() {
  folder <- system.file("extdata", "dad-aldehydes", package = "measure")
  readings <- utils::read.csv(file.path(folder, "readings.csv.gz"))
  waves <- as.numeric(sub("nm", "", names(readings)[-(1:2)]))
  manifest <- utils::read.csv(file.path(folder, "manifest.csv"))
  get <- function(id, ...) {
    rows <- readings$run_id == id
    measure_dad_prepare(
      as.matrix(readings[rows, -(1:2)]),
      readings$time[rows],
      waves,
      run_id = id,
      units = c(time = "min", wavelength = "nm", value = "mAU"),
      ...
    )
  }
  corrected <- function(id) {
    series <- manifest$series[manifest$run_id == id]
    blank <- manifest$run_id[
      manifest$series == series & manifest$run_type == "blank"
    ][1]
    get(
      id,
      time_range = c(0.56, 0.94),
      blank = get(blank),
      blank_alignment = "interpolate"
    )
  }
  list(manifest = manifest, get = get, corrected = corrected)
}

test_that("a measured blank removes the gradient and the calibration offset", {
  runs <- aldehyde_runs()
  standards <- runs$manifest[runs$manifest$run_type == "standard", ]
  quiet <- function(s) {
    keep <- (s$times > 0.6 & s$times < 0.77) | (s$times > 0.88 & s$times < 0.94)
    sqrt(mean(s$matrix[keep, ]^2))
  }
  area <- function(s, channel) {
    keep <- s$times > 0.78 & s$times < 0.86
    .trapezoid(s$times[keep], s$matrix[keep, channel])
  }
  rows <- standards[standards$compound == "benzaldehyde", ]
  raw <- lapply(rows$run_id, runs$get)
  corrected <- lapply(rows$run_id, runs$corrected)
  # The limits are those of tools/dad/tolerances-aldehydes.csv.
  left <- vapply(corrected, quiet, 0) / vapply(raw, quiet, 0)
  expect_true(all(left <= 0.5))

  channel <- which(raw[[1]]$wavelengths == 248)
  offset <- function(signals) {
    line <- stats::lm(vapply(signals, area, 0, channel) ~ rows$conc_mm)
    expect_gte(summary(line)$r.squared, 0.995)
    abs(stats::coef(line)[[1]] / stats::coef(line)[[2]])
  }
  expect_lt(offset(corrected), 0.2 * offset(raw))
})

test_that("spectra from a measured mixture match the pure standards", {
  runs <- aldehyde_runs()
  window <- c(0.78, 0.86)
  x <- measure_dad_deconvolve(
    runs$corrected("mixture3-1"),
    time_range = window,
    n_components = 3
  )
  pure <- lapply(c("ba-100", "ome-100", "nme2-100"), function(id) {
    s <- runs$corrected(id)
    keep <- s$times >= window[1] & s$times <= window[2]
    list(
      spectrum = colSums(s$matrix[keep, ]),
      apex = s$times[keep][which.max(rowSums(s$matrix[keep, ]))]
    )
  })
  for (j in 1:3) {
    a <- x$spectra[j, ]
    b <- pure[[j]]$spectrum
    expect_gte(sum(a * b) / sqrt(sum(a^2) * sum(b^2)), 0.99)
    expect_lte(abs(x$components$apex_time[j] - pure[[j]]$apex), 0.02)
  }
})
