test_that("every view draws for resolved, unresolved and failed results", {
  failed <- measure_dad_deconvolve(matrix(0, 20, 5), shape = "gaussian")
  fits <- list(dad_fit(dad_pair()), dad_fit(dad_pair(same = TRUE)), failed)
  types <- c("profiles", "spectra", "planes", "residuals", "candidates", "raw")
  for (fit in fits) {
    for (type in types) {
      plot <- ggplot2::autoplot(fit, type = type)
      expect_s3_class(plot, "ggplot")
      expect_no_error(ggplot2::ggplot_build(plot))
    }
  }
})

test_that("an unresolved result says so on the plot", {
  label <- function(fit) {
    labels <- ggplot2::autoplot(fit)$labels
    paste(labels$title, labels$subtitle)
  }
  expect_match(label(dad_fit(dad_pair(same = TRUE))), "UNRESOLVED")
  expect_no_match(label(dad_fit(dad_pair())), "UNRESOLVED")
})

test_that("axes carry the declared units", {
  plot <- ggplot2::autoplot(dad_fit(dad_pair()))
  expect_match(plot$labels$x, "min")
  expect_match(plot$labels$y, "mAU")
})

test_that("runs, batches, signals and peaks have plots", {
  run <- list(data = dad_pair(), times = dad_times(), wavelengths = dad_waves())
  batch <- measure_dad_batch(
    list(a = run),
    measure_dad_settings(deconvolve = list(shape = "gaussian"))
  )
  for (x in list(
    batch,
    batch$runs$a,
    batch$runs$a$signal,
    batch$runs$a$peaks
  )) {
    expect_no_error(ggplot2::ggplot_build(ggplot2::autoplot(x)))
  }
  light <- dad_prepare(dad_pair(), keep_raw = FALSE)
  expect_error(
    ggplot2::autoplot(dad_fit(light), type = "raw"),
    "keep_raw"
  )
})
