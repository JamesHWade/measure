# Direct R versions of the compiled kernels. They follow the definitions step
# by step, so they are slow and easy to check.

als_reference <- function(y, lambda, p, max_iter) {
  n <- length(y)
  penalty <- lambda * crossprod(diff(diag(n), differences = 2))
  w <- rep(1, n)
  baseline <- y
  for (iter in seq_len(max_iter)) {
    updated <- as.numeric(solve(diag(w) + penalty, w * y))
    change <- max(abs(updated - baseline))
    baseline <- updated
    if (change < 1e-6 * (max(abs(y)) + 1e-10)) {
      break
    }
    w <- ifelse(y - baseline > 0, p, 1 - p)
  }
  baseline
}

scan_reference <- function(value, peak, step) {
  base <- peak
  i <- peak + step
  while (i >= 1 && i <= length(value)) {
    if (is.na(value[i]) || value[i] > value[peak]) {
      break
    }
    if (value[i] < value[base]) {
      base <- i
    }
    i <- i + step
  }
  base
}

test_that("ALS matches the definition", {
  withr::local_seed(11)
  x <- seq(0, 10, length.out = 150)
  y <- 0.4 + 0.05 * x + dnorm(x, 4, 0.3) + rnorm(150, sd = 0.01)
  for (lambda in c(1e2, 1e5)) {
    for (p in c(0.001, 0.05)) {
      corrected <- .als_single(new_measure_tbl(x, y), lambda, p, 20)
      expect_equal(
        corrected$value,
        y - als_reference(y, lambda, p, 20),
        tolerance = 1e-7
      )
    }
  }
})

test_that("prominence bases match an exhaustive scan", {
  withr::local_seed(12)
  signals <- list(
    noise = rnorm(300),
    ties = round(rnorm(300), 1),
    plateaus = rep(sample(1:6, 100, replace = TRUE), each = 3),
    gaps = replace(rnorm(300), c(40, 41, 150, 299), NA),
    rising = seq_len(50) + rep(c(0, 1.5), 25)
  )
  for (name in names(signals)) {
    value <- as.double(signals[[name]])
    peaks <- .local_maxima(replace(value, is.na(value), -Inf))
    peaks <- peaks[!is.na(value[peaks])]
    bases <- .Call(measure_prominence, value, as.integer(peaks))
    expect_identical(
      bases[[1]],
      as.integer(vapply(peaks, scan_reference, 1, value = value, step = -1)),
      label = paste("left bases:", name)
    )
    expect_identical(
      bases[[2]],
      as.integer(vapply(peaks, scan_reference, 1, value = value, step = 1)),
      label = paste("right bases:", name)
    )
  }
})

test_that("ridge smoothing solves the documented system", {
  withr::local_seed(13)
  y <- rnorm(40)
  w <- runif(40)^4
  penalty <- 1e3 * crossprod(diff(diag(40), differences = 2))
  expect_equal(
    .whittaker_ridge(y, w, 1e3),
    as.numeric(solve(diag(w + 1e-6) + penalty, w * y)),
    tolerance = 1e-8
  )
})

test_that("a missing reading makes the whole advanced baseline missing", {
  y <- c(1, 2, NA, 4, 3, 2, 1, 1, 1, 1, 1, 1)
  missing <- rep(NA_real_, 12)
  expect_warning(aspls <- .aspls_baseline(y, 10, 0.5, 5, 1e-3), "NA value")
  expect_equal(aspls, missing)
  expect_warning(iarpls <- .iarpls_baseline(y, 10, 10, 5, 1e-3), "NA value")
  expect_equal(iarpls, missing)
  expect_warning(fastchrom <- .fastchrom_baseline(y, 10, 5, 3), "NA value")
  expect_equal(fastchrom, missing)
})
