# Benchmark of the DAD engines on simulated runs with known truth.
#
#   Rscript tools/dad/benchmark.R [output directory]
#
# Limits come from tolerances.csv, which was committed before this script. Three
# algorithms see the same arrays:
#
# * wavelength-resolved decomposition, native and MOCCA2 (when installed)
# * one-dimensional curve fitting with step_measure_peaks_deconvolve(), on the
#   trace summed over wavelength
#
# Truth is either the fitted peak shape ("model") or something else: a
# log-normal peak, or a plate-by-plate migration with a Langmuir isotherm
# ("migration").

Sys.setenv(
  OMP_NUM_THREADS = 1,
  OPENBLAS_NUM_THREADS = 1,
  VECLIB_MAXIMUM_THREADS = 1
)
suppressPackageStartupMessages({
  pkgload::load_all(quiet = TRUE)
  library(recipes)
})
args <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(args) > 0L) args[[1L]] else "tools/dad/results"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
tolerances <- read.csv("tools/dad/tolerances.csv")
limit <- stats::setNames(tolerances$limit, tolerances$rule)

times <- seq(0, 10, by = 0.025)
waves <- seq(210, 390, by = 4)
# Seeds 1 to 5, 11 to 15, 21 to 25 and 31 to 45 were used for earlier versions of
# the method, or while changing it. These seeds were first used after the last
# change.
seeds <- 51:55

# --- Truth --------------------------------------------------------------------

bemg <- function(center, width = 0.1, left = 0.01, right = 0.05) {
  y <- peak_model_value(
    bemg_peak_model(),
    times,
    list(
      height = 1,
      center = center,
      width = width,
      tau_left = left,
      tau_right = right
    )
  )
  y / max(y)
}
lognormal <- function(center, width = 0.1, skew = 0.25) {
  z <- 1 + skew * (times - center) / width
  y <- ifelse(z > 0, exp(-0.5 * (log(pmax(z, 1e-300)) / skew)^2), 0)
  y / max(y)
}
# Plates in series. The mobile share falls as 1 / (1 + k / (1 + b * amount)), so
# a loaded peak moves faster at its top and tails.
migration <- function(k, load, plates = 400L, dt = 0.0025) {
  mobile <- amount <- numeric(plates)
  amount[1:4] <- load / 4
  steps <- 4000L
  out <- numeric(steps)
  for (i in seq_len(steps)) {
    share <- 1 / (1 + k / (1 + amount))
    mobile <- amount * share
    out[i] <- mobile[plates]
    amount <- amount - mobile + c(0, mobile[-plates])
  }
  y <- stats::approx(seq_len(steps) * dt, out, xout = times, rule = 2)$y
  y / max(y)
}
band <- function(center, width = 16) exp(-0.5 * ((waves - center) / width)^2)
s_a <- band(250) + 0.3 * band(320, 20)
s_b <- band(285) + 0.15 * band(350, 15)
s_c <- band(230, 12)
# Similar to s_a: cosine about 0.999.
s_near <- s_a + 0.045 * band(285)

peaks <- function(profiles, spectra) {
  list(C = do.call(cbind, profiles), S = do.call(rbind, spectra))
}

# expect: "resolve" when the data settle the answer, "flag" when they do not,
# and "one" when a single component is the right answer.
cases <- list(
  pure_model = list(peaks(list(bemg(4)), list(s_a)), "model", "one"),
  pure_lognormal = list(
    peaks(list(lognormal(4)), list(s_a)),
    "lognormal",
    "one"
  ),
  pure_tailing = list(
    peaks(list(bemg(4, 0.08, 0.01, 0.3)), list(s_a)),
    "model",
    "one"
  ),
  pure_migration = list(
    peaks(list(migration(3, 3)), list(s_a)),
    "migration",
    "one"
  ),
  shoulder_model = list(
    peaks(list(bemg(4), 0.5 * bemg(4.25)), list(s_a, s_b)),
    "model",
    "resolve"
  ),
  shoulder_lognormal = list(
    peaks(list(lognormal(4), 0.5 * lognormal(4.3)), list(s_a, s_b)),
    "lognormal",
    "resolve"
  ),
  tailing_pair_model = list(
    peaks(
      list(bemg(4, 0.08, 0.01, 0.25), 0.5 * bemg(4.5, 0.08, 0.01, 0.2)),
      list(s_a, s_b)
    ),
    "model",
    "resolve"
  ),
  tailing_pair_migration = list(
    peaks(list(migration(3, 3), 0.5 * migration(3.4, 1)), list(s_a, s_b)),
    "migration",
    "resolve"
  ),
  barely_resolved_model = list(
    peaks(list(bemg(4), bemg(4.1)), list(s_a, s_b)),
    "model",
    "resolve"
  ),
  barely_resolved_lognormal = list(
    peaks(list(lognormal(4), lognormal(4.1)), list(s_a, s_b)),
    "lognormal",
    "resolve"
  ),
  three_components = list(
    peaks(
      list(bemg(4), 0.7 * bemg(4.25), 0.5 * bemg(4.5)),
      list(s_a, s_b, s_c)
    ),
    "model",
    "resolve"
  ),
  minor_one_percent = list(
    peaks(list(bemg(4), 0.01 * bemg(4.3)), list(s_a, s_b)),
    "model",
    "resolve"
  ),
  near_identical_spectra = list(
    peaks(list(bemg(4), bemg(4.25)), list(s_a, s_near)),
    "model",
    "flag"
  ),
  identical_spectra = list(
    peaks(list(bemg(4), bemg(4.25)), list(s_a, s_a)),
    "model",
    "flag"
  ),
  identical_spectra_apart = list(
    peaks(list(bemg(3.5), bemg(4.6)), list(s_a, s_a)),
    "model",
    "resolve"
  ),
  identical_spectra_close = list(
    peaks(list(bemg(4), 0.5 * bemg(4.2)), list(s_a, s_a)),
    "model",
    "flag"
  ),
  identical_spectra_closer = list(
    peaks(list(bemg(4), bemg(4.15)), list(s_a, s_a)),
    "model",
    "flag"
  ),
  minor_two_percent_lognormal = list(
    peaks(list(lognormal(4), 0.02 * lognormal(4.35)), list(s_a, s_b)),
    "lognormal",
    "resolve"
  ),
  minor_two_percent_migration = list(
    peaks(list(migration(3, 3), 0.02 * migration(3.6, 1)), list(s_a, s_b)),
    "migration",
    "resolve"
  ),
  heavy_overload_pair = list(
    peaks(list(migration(3, 8), 0.5 * migration(3.4, 3)), list(s_a, s_b)),
    "migration",
    "resolve"
  ),
  two_different_shapes = list(
    peaks(
      list(lognormal(4), 0.5 * bemg(4.35, 0.08, 0.01, 0.2)),
      list(s_a, s_b)
    ),
    "mixed",
    "resolve"
  ),
  exact_coelution = list(
    peaks(list(bemg(4), bemg(4)), list(s_a, s_b)),
    "model",
    "flag"
  ),
  low_signal = list(
    peaks(list(0.004 * bemg(4), 0.002 * bemg(4.25)), list(s_a, s_b)),
    "model",
    "flag"
  ),
  saturated_declared = list(
    peaks(list(bemg(4), 0.5 * bemg(4.25)), list(s_a, s_b)),
    "model",
    "flag"
  ),
  saturated_undeclared = list(
    peaks(list(bemg(4), 0.5 * bemg(4.25)), list(s_a, s_b)),
    "model",
    "flag"
  ),
  drift_uncorrected = list(
    peaks(list(bemg(4), 0.5 * bemg(4.25)), list(s_a, s_b)),
    "model",
    "flag"
  ),
  drift_corrected = list(
    peaks(list(bemg(4), 0.5 * bemg(4.25)), list(s_a, s_b)),
    "model",
    "resolve"
  ),
  blank_matched = list(
    peaks(list(bemg(4), 0.5 * bemg(4.25)), list(s_a, s_b)),
    "model",
    "resolve"
  ),
  blank_from_other_gradient = list(
    peaks(list(bemg(4), 0.5 * bemg(4.25)), list(s_a, s_b)),
    "model",
    "flag"
  )
)

noise <- function(seed, sd = 1e-3) {
  set.seed(seed)
  matrix(stats::rnorm(length(times) * length(waves), sd = sd), length(times))
}
drift <- outer(
  0.05 + 0.03 * times / 10 + 0.02 * sin(times / 2),
  1 + (waves - 300) / 300
)

prepare <- function(name, truth, seed) {
  clean <- truth$C %*% truth$S
  y <- clean + noise(seed)
  extra <- list()
  if (startsWith(name, "saturated")) {
    extra$saturation_limit <- if (name == "saturated_declared") 0.6
    y <- pmin(y, 0.6)
  }
  if (startsWith(name, "drift")) {
    y <- y + 2 * drift
    if (name == "drift_corrected") extra$baseline <- "arpls"
  }
  if (startsWith(name, "blank")) {
    y <- y + 2 * drift
    shape <- if (name == "blank_matched") {
      2 * drift
    } else {
      1.2 * drift[rev(seq_along(times)), ]
    }
    extra$blank <- measure_dad_prepare(
      shape + noise(seed + 100),
      times,
      waves,
      run_id = "blank"
    )
  }
  do.call(measure_dad_prepare, c(list(y, times, waves, run_id = name), extra))
}

# --- Methods ------------------------------------------------------------------

two_d <- function(...) {
  fixed <- list(...)
  function(signal, truth) {
    fit <- tryCatch(
      do.call(
        measure_dad_deconvolve,
        c(list(signal, time_range = c(2.8, 7)), fixed)
      ),
      error = identity
    )
    if (inherits(fit, "error")) {
      return(list(status = "error", usable = FALSE, k = 0L))
    }
    list(
      status = fit$status,
      usable = fit$usable,
      k = fit$n_components,
      areas = fit$components$total_area,
      apex = fit$components$apex_time,
      C = fit$profiles,
      S = fit$spectra,
      times = fit$times
    )
  }
}
one_d <- function(known = FALSE) {
  function(signal, truth) {
    keep <- signal$times >= 2.8 & signal$times <= 7
    long <- data.frame(
      id = "a",
      time = signal$times[keep],
      value = rowSums(signal$matrix)[keep]
    )
    fit <- tryCatch(
      suppressWarnings({
        found <- recipe(value ~ ., long) |>
          update_role(id, new_role = "id") |>
          step_measure_input_long(value, location = vars(time)) |>
          step_measure_peaks_detect(
            # Above noise: fitting every noise maximum would be unfair, and slow.
            min_prominence = max(
              0.03 * max(long$value),
              6e-3 * sqrt(length(waves))
            )
          ) |>
          prep() |>
          bake(NULL)
        if (known) {
          at <- sort(times[apply(truth$C, 2L, which.max)])
          one <- found$.peaks[[1L]][rep(1L, length(at)), ]
          one$peak_id <- seq_along(at)
          one$location <- at
          one$height <- stats::approx(long$time, long$value, at)$y
          one$left_base <- pmax(at - 0.4, 2.8)
          one$right_base <- pmin(at + 0.4, 7)
          found$.peaks <- list(one)
        }
        recipe(found) |>
          step_measure_peaks_deconvolve(model = "bemg", optimizer = "lbfgsb") |>
          prep() |>
          bake(NULL)
      }),
      error = identity
    )
    if (inherits(fit, "error")) {
      return(list(status = "error", usable = FALSE, k = 0L))
    }
    found <- fit$.peaks[[1L]]
    # The step has no status, so every result it returns counts as usable.
    list(
      status = "no status",
      usable = TRUE,
      k = nrow(found),
      areas = found$area,
      apex = found$location
    )
  }
}
methods <- list(
  native_auto = two_d(),
  native_bemg = two_d(shape = "bemg"),
  native_mcr_als = two_d(method = "mcr_als"),
  curve_fit_1d = one_d(),
  # The same fit, told how many peaks there are and where.
  curve_fit_1d_told = one_d(known = TRUE)
)
# Python must not start before the workers fork, so look for it in a child.
has_mocca2 <- isTRUE(parallel::mclapply(1, function(i) .mocca2_available())[[
  1L
]])
if (has_mocca2) {
  methods$mocca2_bemg <- two_d(engine = "mocca2", shape = "bemg")
  methods$mocca2_auto <- two_d(engine = "mocca2")
  methods$mocca2_fraser_suzuki <- two_d(
    engine = "mocca2",
    shape = "fraser_suzuki"
  )
  methods$mocca2_bemg_relaxed <- two_d(
    engine = "mocca2",
    shape = "bemg",
    profile_refinement = "nonnegative"
  )
} else {
  message("MOCCA2 is not installed, so only the native methods run.")
}

# --- Scores -------------------------------------------------------------------

score <- function(found, truth, kind, expect) {
  k <- ncol(truth$C)
  areas <- apply(truth$C, 2L, function(y) .trapezoid(times, y)) *
    rowSums(truth$S)
  out <- list(
    status = found$status,
    usable = found$usable,
    k_true = k,
    k_found = found$k,
    area_error = NA_real_,
    spectrum_cosine = NA_real_,
    profile_cosine = NA_real_,
    apex_error_scans = NA_real_
  )
  if (found$k == k) {
    first <- order(found$apex)
    top <- times[apply(truth$C, 2L, which.max)]
    out$area_error <- max(abs(found$areas[first] / areas - 1))
    out$apex_error_scans <- max(abs(found$apex[first] - top)) / diff(times[1:2])
    if (!is.null(found$C)) {
      rows <- match(round(found$times, 6), round(times, 6))
      cosine <- function(a, b) sum(a * b) / sqrt(sum(a^2) * sum(b^2))
      out$spectrum_cosine <- min(vapply(
        seq_len(k),
        function(j) cosine(found$S[first[j], ], truth$S[j, ]),
        0
      ))
      out$profile_cosine <- min(vapply(
        seq_len(k),
        function(j) cosine(found$C[, first[j]], truth$C[rows, j]),
        0
      ))
    }
  }
  area_limit <- limit[[
    if (kind == "model") "area_error_model_truth" else "area_error_other_truth"
  ]]
  at_least <- function(value, rule) is.na(value) || value >= limit[[rule]]
  broken <- found$status == "error" || anyNA(found$areas)
  good <- !broken &&
    found$k == k &&
    out$area_error <= area_limit &&
    out$apex_error_scans <= limit[["apex_error"]] &&
    at_least(out$spectrum_cosine, "spectrum_cosine") &&
    at_least(out$profile_cosine, "profile_cosine")
  wrong <- found$k != k || out$area_error > limit[["overconfident_area_error"]]
  out$verdict <- if (broken) {
    "error"
  } else if (!found$usable) {
    if (expect == "flag") "flagged, as it should be" else "withheld"
  } else if (good) {
    "correct"
  } else if (wrong) {
    "overconfident"
  } else {
    "outside tolerance"
  }
  out
}

jobs <- expand.grid(seed = seeds, case = names(cases), stringsAsFactors = FALSE)
run_job <- function(i) {
  name <- jobs$case[i]
  case <- cases[[name]]
  signal <- prepare(name, case[[1L]], jobs$seed[i])
  tried <- lapply(methods, function(method) {
    begin <- proc.time()[["elapsed"]]
    found <- method(signal, case[[1L]])
    list(found = found, seconds = proc.time()[["elapsed"]] - begin)
  })
  rows <- do.call(
    rbind,
    lapply(names(methods), function(m) {
      cbind(
        data.frame(
          case = name,
          truth = case[[2L]],
          expected = case[[3L]],
          method = m,
          seed = jobs$seed[i],
          seconds = tried[[m]]$seconds
        ),
        as.data.frame(
          score(tried[[m]]$found, case[[1L]], case[[2L]], case[[3L]])
        )
      )
    })
  )
  kept <- lapply(tried, `[[`, "found")
  list(rows = rows, agreement = compare_engines(kept, name, jobs$seed[i]))
}
# Both engines fit the same shape here, so where both call the result usable
# they should agree.
compare_engines <- function(kept, name, seed) {
  a <- kept$native_bemg
  b <- kept$mocca2_bemg
  if (is.null(b) || !a$usable || !b$usable) {
    return(NULL)
  }
  same <- a$k == b$k
  cosine <- function(j) {
    x <- a$C[, j]
    y <- b$C[, j]
    sum(x * y) / sqrt(sum(x^2) * sum(y^2))
  }
  data.frame(
    case = name,
    seed = seed,
    k_native = a$k,
    k_mocca2 = b$k,
    lowest_profile_cosine = if (same) {
      min(vapply(seq_len(a$k), cosine, 0))
    } else {
      NA_real_
    },
    largest_area_difference = if (same) {
      max(abs(a$areas / b$areas - 1))
    } else {
      NA_real_
    }
  )
}
cores <- max(1L, min(14L, parallel::detectCores() - 4L))
done <- parallel::mclapply(
  seq_len(nrow(jobs)),
  run_job,
  mc.cores = cores,
  mc.preschedule = FALSE
)
failed <- vapply(done, inherits, TRUE, "try-error")
if (any(failed)) {
  stop("Jobs failed: ", toString(which(failed)), "\n", done[failed][[1L]])
}
results <- do.call(rbind, lapply(done, `[[`, "rows"))
number <- vapply(results, is.double, TRUE)
results[number] <- lapply(results[number], signif, 4)
write.csv(results, file.path(out_dir, "simulated.csv"), row.names = FALSE)
agreement <- do.call(rbind, lapply(done, `[[`, "agreement"))
if (!is.null(agreement)) {
  agreement$within_tolerance <- !is.na(agreement$lowest_profile_cosine) &
    agreement$lowest_profile_cosine >= limit[["engine_profile_cosine"]]
  number <- vapply(agreement, is.double, TRUE)
  agreement[number] <- lapply(agreement[number], signif, 6)
  write.csv(
    agreement,
    file.path(out_dir, "engine-agreement.csv"),
    row.names = FALSE
  )
  cat(
    "Engines agree in",
    sum(agreement$within_tolerance),
    "of",
    nrow(agreement),
    "runs that both call usable.\n"
  )
}

summary <- as.data.frame.matrix(table(results$method, results$verdict))
write.csv(
  cbind(method = rownames(summary), summary),
  file.path(out_dir, "summary.csv"),
  row.names = FALSE
)
print(summary)
worst <- tapply(results$verdict, results[c("case", "method")], function(v) {
  paste(sprintf("%d %s", table(v), names(table(v))), collapse = ", ")
})
write.csv(
  cbind(case = names(cases), as.data.frame(worst)[names(cases), ]),
  file.path(out_dir, "by-case.csv"),
  row.names = FALSE
)
