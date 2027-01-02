# Calibrate real LC-DAD standards with both engines, and check the result
# against tolerances.csv.
#
#   Rscript tools/dad/coffee-standards.R [output directory]
#
# The data are 16 injections of a four-compound standard mixture. See
# inst/extdata/dad-coffee-standards/README.md for source and license.

Sys.setenv(
  OMP_NUM_THREADS = 1,
  OPENBLAS_NUM_THREADS = 1,
  VECLIB_MAXIMUM_THREADS = 1
)
suppressPackageStartupMessages(pkgload::load_all(quiet = TRUE))
args <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(args) > 0L) args[[1L]] else "tools/dad/results"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
tolerances <- read.csv("tools/dad/tolerances.csv")
limit <- stats::setNames(tolerances$limit, tolerances$rule)

folder <- "inst/extdata/dad-coffee-standards"
counts <- read.csv(file.path(folder, "counts.csv.gz"))
manifest <- read.csv(file.path(folder, "manifest.csv"))
waves <- as.numeric(sub("nm", "", names(counts)[-(1:3)]))
# Each pair absorbs most strongly near one of these wavelengths.
compounds <- data.frame(
  compound = c(
    "kahweol",
    "cafestol",
    "kahweol_palmitate",
    "cafestol_palmitate"
  ),
  wavelength = c(290, 226, 290, 226)
)

settings <- function(engine, shape) {
  measure_dad_settings(
    prepare = list(
      units = c(time = "min", wavelength = "nm", value = "counts"),
      baseline = "linear"
    ),
    windows = data.frame(start = 18.1, end = 21.8),
    deconvolve = list(
      engine = engine,
      shape = shape,
      max_components = 5,
      # No peak here. The noise is smooth, so differences between neighboring
      # scans would understate it.
      noise_time_range = c(21.5, 22)
    )
  )
}

measure_run <- function(i, engine, shape) {
  rows <- counts$run == manifest$run[i]
  begin <- proc.time()[["elapsed"]]
  run <- measure_dad_process(
    list(
      data = as.matrix(counts[rows, -(1:3)]),
      times = counts$time[rows],
      wavelengths = waves
    ),
    settings(engine, shape),
    run_id = manifest$run_id[i]
  )
  seconds <- proc.time()[["elapsed"]] - begin
  fit <- run$results[[1L]]
  if (is.null(fit)) {
    stop(run$summary$message)
  }
  k <- fit$n_components
  out <- data.frame(
    engine = engine,
    shape = shape,
    shape_used = fit$settings$shape,
    run_id = manifest$run_id[i],
    status = fit$status,
    usable = fit$usable,
    n_components = k,
    supported_counts = paste(fit$supported_counts, collapse = " "),
    noise_ratio = fit$noise_ratio,
    seconds = seconds,
    compound = NA_character_,
    nominal_mg_l = NA_real_,
    apex_time = NA_real_,
    area = NA_real_,
    area_se = NA_real_
  )
  if (k != 4L) {
    return(out)
  }
  # Elution order assigns the names. This is an inference; see the README.
  column <- match(compounds$wavelength, fit$wavelengths)
  out <- out[rep(1L, 4L), ]
  out$compound <- compounds$compound
  out$nominal_mg_l <- as.numeric(manifest[
    i,
    paste0(compounds$compound, "_mg_l")
  ])
  out$apex_time <- fit$components$apex_time
  out$area <- fit$wavelength_areas[cbind(1:4, column)]
  out$area_se <- out$area * fit$components$area_se / fit$components$area
  out
}

engines <- c(
  "native",
  if (isTRUE(parallel::mclapply(1, function(i) .mocca2_available())[[1L]])) {
    "mocca2"
  }
)
jobs <- expand.grid(
  run = seq_len(nrow(manifest)),
  engine = engines,
  shape = c("bemg", "auto"),
  stringsAsFactors = FALSE
)
cores <- max(1L, min(14L, parallel::detectCores() - 4L))
done <- parallel::mclapply(
  seq_len(nrow(jobs)),
  function(j) measure_run(jobs$run[j], jobs$engine[j], jobs$shape[j]),
  mc.cores = cores,
  mc.preschedule = FALSE
)
failed <- vapply(done, inherits, TRUE, "try-error")
if (any(failed)) {
  stop(done[failed][[1L]])
}
runs <- do.call(rbind, done)

# Only usable results enter a calibration. Weighted 1/x, as is usual when the
# levels span two orders of magnitude.
calibrate <- function(d) {
  used <- d[d$usable, ]
  fit <- stats::lm(area ~ nominal_mg_l, used, weights = 1 / nominal_mg_l)
  found <- (used$area - stats::coef(fit)[[1L]]) / stats::coef(fit)[[2L]]
  error <- abs(found / used$nominal_mg_l - 1)
  high <- used$nominal_mg_l >= 20
  plain <- stats::lm(area ~ nominal_mg_l, used)
  r2 <- summary(plain)$r.squared
  median_error <- stats::median(error[high])
  data.frame(
    engine = d$engine[1L],
    shape = d$shape[1L],
    compound = d$compound[1L],
    runs_used = nrow(used),
    runs_withheld = sum(!d$usable),
    lowest_used_mg_l = min(used$nominal_mg_l),
    r_squared = r2,
    weighted_r_squared = summary(fit)$r.squared,
    median_error_20_up = median_error,
    largest_error_20_up = max(error[high]),
    largest_error_below_20 = if (!all(high)) max(error[!high]) else NA_real_,
    within_tolerance = r2 >= limit[["real_calibration_r2"]] &&
      median_error <= limit[["real_backcalculated_error"]]
  )
}
named <- runs[!is.na(runs$compound), ]
calibration <- do.call(
  rbind,
  lapply(
    split(named, list(named$compound, named$engine, named$shape), drop = TRUE),
    calibrate
  )
)
for (name in c("runs", "calibration")) {
  value <- get(name)
  number <- vapply(value, is.double, TRUE)
  value[number] <- lapply(value[number], signif, 5)
  write.csv(
    value,
    file.path(out_dir, paste0("coffee-", name, ".csv")),
    row.names = FALSE
  )
}
print(unique(runs[c(
  "engine",
  "shape",
  "shape_used",
  "run_id",
  "status",
  "n_components",
  "noise_ratio",
  "seconds"
)]))
print(calibration, row.names = FALSE)
