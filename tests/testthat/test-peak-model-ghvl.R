test_that("the generalized HVL model contains its simpler relatives", {
  model <- ghvl_peak_model()
  expect_true(has_peak_model("ghvl"))
  x <- seq(0, 10, by = 0.05)
  p <- list(
    height = 2,
    center = 5,
    width = 0.4,
    asymmetry = 0,
    distortion = 0
  )
  expect_equal(
    peak_model_value(model, x, p),
    peak_model_value(gaussian_peak_model(), x, p[1:3])
  )
  # The published HVL function.
  p$distortion <- 3
  z <- (x - 5) / 0.4
  hvl <- 2 /
    3 *
    exp(-z^2 / 2) /
    (1 / (exp(3) - 1) + (1 + pracma::erf(z / sqrt(2))) / 2)
  expect_equal(peak_model_value(model, x, p), hvl)
  # Without distortion it is a Fraser-Suzuki peak with the same skew.
  p[c("asymmetry", "distortion")] <- list(0.3, 0)
  skewed <- peak_model_value(model, x, p)
  fs <- list(
    height = 2 * exp(0.3^2 / 2),
    center = 5 + 0.4 * (exp(-0.3^2) - 1) / 0.3,
    width = 0.4 * exp(-0.3^2),
    asymmetry = 0.3
  )
  expect_equal(skewed, peak_model_value(fraser_suzuki_peak_model(), x, fs))
})

test_that("the generalized HVL area is exact, and the sign sets the tail", {
  model <- ghvl_peak_model()
  for (a in c(-0.3, 0, 0.2)) {
    for (d in c(-8, -1e-9, 0, 1e-5, 6)) {
      p <- list(
        height = 2,
        center = 5,
        width = 0.3,
        asymmetry = a,
        distortion = d
      )
      y <- function(x) peak_model_value(model, x, p)
      part <- function(lo, hi) {
        stats::integrate(y, lo, hi, rel.tol = 1e-9, subdivisions = 2000)$value
      }
      expect_equal(peak_model_area(model, p, c(4.8, 5.6)), part(4.8, 5.6))
      expect_equal(
        peak_model_area(model, p),
        part(0, 4) + part(4, 5) + part(5, 6) + part(6, 15),
        tolerance = 1e-6
      )
    }
  }
  x <- seq(0, 10, by = 0.01)
  p$asymmetry <- 0
  p$distortion <- 6
  tailing <- peak_model_value(model, x, p)
  p$distortion <- -6
  expect_equal(peak_model_value(model, x, p), rev(tailing))
  expect_gt(sum(tailing[x > x[which.max(tailing)]]), 0.6 * sum(tailing))
})

test_that("an overloaded pair is fitted from generalized HVL starting values", {
  model <- ghvl_peak_model()
  x <- seq(0, 12, by = 0.02)
  make <- function(height, center, d) {
    list(
      height = height,
      center = center,
      width = 0.3,
      asymmetry = 0,
      distortion = d
    )
  }
  one <- make(3, 4.5, 6)
  two <- make(2, 7, -4)
  y <- peak_model_value(model, x, one) + peak_model_value(model, x, two)
  data <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(x, y)))
  )
  peaks <- recipes::recipe(~., data = data) |>
    step_measure_peaks_detect(min_height = 0.2, min_prominence = 0.1) |>
    step_measure_peaks_deconvolve(model = "ghvl", optimizer = "lbfgsb") |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)
  peaks <- peaks$.peaks[[1]]
  expect_equal(
    peaks$area,
    c(peak_model_area(model, one), peak_model_area(model, two)),
    tolerance = 0.01
  )
})

test_that("unusable generalized HVL parameters are refused", {
  model <- ghvl_peak_model()
  p <- list(height = 1, center = 1, width = 0, asymmetry = 0, distortion = 0)
  expect_true(all(is.na(peak_model_value(model, 1:3, p))))
  expect_error(peak_model_area(model, p), "width")
  p$width <- 1
  p$distortion <- NA_real_
  expect_error(peak_model_area(model, p), "distortion")
})
