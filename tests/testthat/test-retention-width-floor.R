test_that("a synthetic variance floor is recovered", {
  scale <- exp(seq(-2, 2, length.out = 8))
  offset <- -0.7
  floor <- 0.35
  width <- sqrt((scale * exp(offset))^2 + floor^2)

  fit <- .retention_fit_floor(scale, width)

  expect_equal(fit$offset, offset, tolerance = 1e-7)
  expect_equal(fit$floor, floor, tolerance = 1e-7)
  expect_lt(fit$sigma, 1e-7)
  expect_identical(
    dimnames(fit$covariance),
    list(c("offset", "floor"), c("offset", "floor"))
  )
  expect_true(is.finite(fit$condition))
})

test_that("a noisy fit agrees with optim and its local covariance", {
  scale <- exp(seq(-2, 2, length.out = 10))
  offset <- -0.7
  floor <- 0.35
  noise <- c(-0.03, 0.02, 0.01, -0.02, 0.04, -0.01, 0.02, -0.03, 0.01, 0.02)
  width <- sqrt((scale * exp(offset))^2 + floor^2) * exp(noise)

  fit <- .retention_fit_floor(scale, width)
  objective <- function(parameters) {
    predicted <- sqrt(
      (scale * exp(parameters[[1L]]))^2 + parameters[[2L]]^2
    )
    sum((log(width) - log(predicted))^2)
  }
  oracle <- stats::optim(
    c(offset, floor),
    objective,
    method = "L-BFGS-B",
    lower = c(-20, 0),
    upper = c(20, 20),
    control = list(factr = 1e3)
  )
  expect_equal(fit$offset, oracle$par[[1L]], tolerance = 1e-5)
  expect_equal(fit$floor, oracle$par[[2L]], tolerance = 1e-5)

  predicted <- sqrt((scale * exp(fit$offset))^2 + fit$floor^2)
  jacobian <- cbind(
    offset = (scale * exp(fit$offset))^2 / predicted^2,
    floor = fit$floor / predicted^2
  )
  expected_covariance <- fit$sigma^2 * solve(crossprod(jacobian))
  expect_equal(fit$covariance, expected_covariance, tolerance = 1e-8)
  expect_equal(
    fit$condition,
    kappa(cbind(jacobian[, 1L], jacobian[, 2L] * fit$floor), exact = TRUE),
    tolerance = 1e-8
  )
})

test_that("the nested zero-floor fit has conditional covariance", {
  scale <- exp(seq(-2, 2, length.out = 7))
  residual <- c(-0.1, 0.03, 0.08, -0.02, 0.04, -0.05, 0.02)
  width <- scale * exp(-0.7 + residual)
  fit <- .retention_fit_floor(scale, width)

  expect_identical(fit$floor, 0)
  expect_equal(fit$offset, -0.7, tolerance = 1e-10)
  expect_equal(fit$sigma, stats::sd(residual), tolerance = 1e-10)
  expect_equal(fit$covariance[1L, 1L], fit$sigma^2 / length(scale))
  expect_true(all(is.na(fit$covariance[2L, ])))
  expect_true(all(is.na(fit$covariance[, 2L])))
  expect_true(is.na(fit$condition))
})

test_that("constant widths and indistinguishable nominal scales fail", {
  scale <- exp(seq(-2, 2, length.out = 6))
  expect_error(
    .retention_fit_floor(scale, rep(0.4, length(scale))),
    "constant|finite plate"
  )
  expect_error(
    .retention_fit_floor(rep(1, length(scale)), scale),
    "indistinguishable|identified"
  )
})

test_that("log profiling is stable under a change of time units", {
  scale <- exp(seq(-2, 2, length.out = 8))
  width <- sqrt((scale * exp(-0.7))^2 + 0.35^2) *
    exp(c(-0.02, 0.01, 0.03, -0.01, 0.02, -0.03, 0.01, 0.02))
  reference <- .retention_fit_floor(scale, width)
  factor <- 1e-80
  scaled <- .retention_fit_floor(scale * factor, width * factor)

  expect_equal(scaled$offset, reference$offset, tolerance = 1e-5)
  expect_equal(scaled$floor / factor, reference$floor, tolerance = 1e-5)
  expect_equal(scaled$sigma, reference$sigma, tolerance = 1e-5)
  expect_equal(scaled$condition, reference$condition, tolerance = 1e-5)
})
