# Check blank correction and component spectra on measured runs with pure
# standards, against tolerances-aldehydes.csv.
#
#   Rscript tools/dad/aldehydes.R [output directory]
#
# See inst/extdata/dad-aldehydes/README.md for the source and license.

Sys.setenv(
  OMP_NUM_THREADS = 1,
  OPENBLAS_NUM_THREADS = 1,
  VECLIB_MAXIMUM_THREADS = 1
)
suppressPackageStartupMessages(pkgload::load_all(quiet = TRUE))
args <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(args) > 0L) args[[1L]] else "tools/dad/results"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
tolerances <- read.csv("tools/dad/tolerances-aldehydes.csv")
limit <- stats::setNames(tolerances$limit, tolerances$rule)

folder <- "inst/extdata/dad-aldehydes"
readings <- read.csv(file.path(folder, "readings.csv.gz"))
manifest <- read.csv(file.path(folder, "manifest.csv"))
waves <- as.numeric(sub("nm", "", names(readings)[-(1:2)]))
runs <- lapply(split(readings, readings$run_id), function(d) {
  list(data = unname(as.matrix(d[-(1:2)])), times = d$time)
})
units <- c(time = "min", wavelength = "nm", value = "mAU")
window <- c(0.78, 0.86)
# Nothing elutes here in the runs of a single compound.
quiet <- function(t) (t > 0.6 & t < 0.77) | (t > 0.88 & t < 0.94)
short <- c(
  benzaldehyde = "ba",
  "4-methoxybenzaldehyde" = "ome",
  "4-(dimethylamino)benzaldehyde" = "nme2"
)

# The blank injected before the runs of the same series.
blank_of <- function(id) {
  series <- manifest$series[manifest$run_id == id]
  hit <- manifest$series == series & manifest$run_type == "blank"
  manifest$run_id[hit][1L]
}
prepare <- function(id, blank = TRUE) {
  get <- function(id, ...) {
    measure_dad_prepare(
      runs[[id]]$data,
      runs[[id]]$times,
      waves,
      run_id = id,
      units = units,
      ...
    )
  }
  if (!blank) {
    return(get(id))
  }
  # The blank starts and ends a fraction of a scan elsewhere.
  get(
    id,
    time_range = c(0.56, 0.94),
    blank = get(blank_of(id)),
    blank_alignment = "interpolate",
    # Some steps are a few percent longer than others. MOCCA2 needs even ones.
    time_grid = 1 / 600
  )
}
trapezoid <- function(x, y) sum(diff(x) * (y[-1L] + y[-length(y)]) / 2)
in_window <- function(t) t >= window[1L] & t <= window[2L]

# Without any model: blank-corrected signal added up over the window.
pure <- lapply(short, function(name) {
  s <- prepare(paste0(name, "-100"))
  keep <- in_window(s$times)
  total <- colSums(s$matrix[keep, ])
  trace <- rowSums(s$matrix[keep, ])
  list(
    spectrum = total / sqrt(sum(total^2)),
    apex = s$times[keep][which.max(trace)]
  )
})

# --- Blank correction ---------------------------------------------------------

standards <- manifest[manifest$run_type == "standard", ]
blank <- do.call(
  rbind,
  lapply(standards$run_id, function(id) {
    before <- prepare(id, blank = FALSE)
    after <- prepare(id)
    rms <- function(s) sqrt(mean(s$matrix[quiet(s$times), ]^2))
    data.frame(
      run_id = id,
      rms_before = rms(before),
      rms_after = rms(after),
      ratio = rms(after) / rms(before)
    )
  })
)
blank$within_tolerance <- blank$ratio <= limit[["blank_residual_ratio"]]

corrections <- list(
  none = list(blank = FALSE, baseline = "none"),
  blank = list(blank = TRUE, baseline = "none"),
  baseline = list(blank = FALSE, baseline = "linear"),
  blank_and_baseline = list(blank = TRUE, baseline = "linear")
)
standard_area <- function(id, how) {
  compound <- standards$compound[standards$run_id == id]
  s <- prepare(id, how$blank)
  keep <- in_window(s$times)
  y <- s$matrix[keep, which.max(pure[[compound]]$spectrum)]
  t <- s$times[keep]
  if (how$baseline == "linear") {
    # A line between the edges of the window.
    y <- y - stats::approx(range(t), y[c(1L, length(y))], t)$y
  }
  trapezoid(t, y)
}
calibration <- do.call(
  rbind,
  lapply(names(corrections), function(name) {
    area <- vapply(
      standards$run_id,
      standard_area,
      0,
      how = corrections[[name]]
    )
    do.call(
      rbind,
      lapply(names(short), function(compound) {
        d <- data.frame(area, conc = standards$conc_mm)[
          standards$compound == compound,
        ]
        line <- stats::lm(area ~ conc, d)
        b <- stats::coef(line)
        data.frame(
          compound = compound,
          correction = name,
          r_squared = summary(line)$r.squared,
          intercept_mm = b[[1L]] / b[[2L]],
          median_error = stats::median(abs(
            (d$area - b[[1L]]) / b[[2L]] / d$conc - 1
          )),
          error_through_origin_at_lowest = d$area[which.min(d$conc)] /
            d$area[which.max(d$conc)] *
            max(d$conc) /
            min(d$conc) -
            1
        )
      })
    )
  })
)
calibration$within_tolerance <- calibration$r_squared >=
  limit[["calibration_r2"]] &
  calibration$median_error <= limit[["back_calculated_error"]]

# --- Components ---------------------------------------------------------------

cosine <- function(a, b) sum(a * b) / sqrt(sum(a^2) * sum(b^2))
methods <- list(
  native_auto = list(engine = "native"),
  native_bemg = list(engine = "native", shape = "bemg")
)
if (isTRUE(parallel::mclapply(1, function(i) .mocca2_available())[[1L]])) {
  methods$mocca2_auto <- list(engine = "mocca2")
}
fit <- function(signal, method, ...) {
  do.call(
    measure_dad_deconvolve,
    c(list(signal, time_range = window, ...), methods[[method]])
  )
}
# Two questions are asked of every run. "searched": what does the analysis say on
# its own? "told": given the number of compounds, are the spectra right? The
# second one was added after the first had withheld every overlapping run. The
# limits stayed as they were.
count_rules <- c("searched", "told")
# Components are matched with the standards in order of elution.
describe <- function(x, compounds) {
  k <- x$n_components
  ordered <- pure[compounds]
  row <- data.frame(
    status = x$status,
    usable = x$usable,
    shape = x$settings$shape,
    n_components = k,
    noise_ratio = x$noise_ratio,
    lowest_cosine = NA_real_,
    largest_apex_shift = NA_real_,
    spectra_agree = NA,
    problems = toString(x$conditions$condition[x$conditions$blocks])
  )
  if (k == length(compounds)) {
    row$lowest_cosine <- min(mapply(
      function(j, p) cosine(x$spectra[j, ], p$spectrum),
      seq_len(k),
      ordered
    ))
    row$largest_apex_shift <- max(abs(
      x$components$apex_time - vapply(ordered, `[[`, 0, "apex")
    ))
    row$spectra_agree <- row$lowest_cosine >=
      limit[["mixture_spectrum_cosine"]] &&
      row$largest_apex_shift <= limit[["match_window"]]
  }
  row
}

mixtures <- manifest$run_id[manifest$run_type == "mixture"]
jobs <- expand.grid(
  run_id = mixtures,
  method = names(methods),
  count = count_rules,
  stringsAsFactors = FALSE
)
run_mixture <- function(i) {
  id <- jobs$run_id[i]
  compounds <- names(short)[seq_len(if (startsWith(id, "mixture3")) 3 else 2)]
  told <- if (jobs$count[i] == "told") length(compounds) else "auto"
  x <- fit(prepare(id), jobs$method[i], n_components = told)
  cbind(jobs[i, ], describe(x, compounds))
}

# A run of one compound should be called one component.
single_jobs <- expand.grid(
  run_id = standards$run_id,
  method = names(methods),
  stringsAsFactors = FALSE
)
run_single <- function(i) {
  id <- single_jobs$run_id[i]
  compound <- standards$compound[standards$run_id == id]
  x <- fit(prepare(id), single_jobs$method[i])
  cbind(
    single_jobs[i, ],
    highest_signal = max(x$signal$matrix),
    baseline_noise = stats::median(x$purity$noise_sd),
    describe(x, compound)
  )
}

# Runs of single compounds added together after blank correction. Every reading
# is measured, and the area of each compound is known.
sums <- list(
  c(ba = "100", ome = "100"),
  c(ba = "100", ome = "025"),
  c(ba = "025", ome = "100"),
  c(ome = "100", nme2 = "100"),
  c(ome = "100", nme2 = "025"),
  c(ome = "025", nme2 = "100"),
  c(ba = "100", nme2 = "100"),
  c(ba = "100", nme2 = "025"),
  c(ba = "025", nme2 = "100"),
  c(ba = "100", ome = "100", nme2 = "100"),
  c(ba = "025", ome = "100", nme2 = "050"),
  c(ba = "100", ome = "025", nme2 = "100"),
  c(ba = "050", ome = "075", nme2 = "025")
)
add_runs <- function(levels) {
  parts <- lapply(paste0(names(levels), "-", levels), prepare)
  times <- seq(0.57, 0.93, by = 1 / 600)
  parts <- lapply(parts, function(s) {
    apply(s$matrix, 2L, function(y) stats::approx(s$times, y, times)$y)
  })
  keep <- in_window(times)
  list(
    signal = measure_dad_prepare(
      Reduce(`+`, parts),
      times,
      waves,
      run_id = paste(names(levels), levels, sep = "-", collapse = "+"),
      units = units
    ),
    areas = vapply(
      parts,
      function(m) trapezoid(times[keep], rowSums(m)[keep]),
      0
    )
  )
}
sum_jobs <- expand.grid(
  sum = seq_along(sums),
  method = names(methods),
  count = count_rules,
  stringsAsFactors = FALSE
)
run_sum <- function(i) {
  levels <- sums[[sum_jobs$sum[i]]]
  made <- add_runs(levels)
  told <- if (sum_jobs$count[i] == "told") length(levels) else "auto"
  x <- fit(made$signal, sum_jobs$method[i], n_components = told)
  row <- describe(x, names(short)[match(names(levels), short)])
  error <- if (x$n_components == length(levels)) {
    max(abs(x$components$total_area / made$areas - 1))
  } else {
    NA_real_
  }
  wrong <- is.na(error) || error > limit[["overconfident_area_error"]]
  cbind(
    data.frame(
      runs = made$signal$source$run_id,
      method = sum_jobs$method[i],
      count = sum_jobs$count[i],
      n_true = length(levels)
    ),
    row,
    largest_area_error = error,
    verdict = if (!row$usable) {
      "withheld"
    } else if (wrong) {
      "overconfident"
    } else if (error <= limit[["summed_area_error"]]) {
      "correct"
    } else {
      "outside tolerance"
    }
  )
}

cores <- max(1L, min(10L, parallel::detectCores() - 4L))
all_jobs <- c(
  lapply(seq_len(nrow(jobs)), function(i) function() run_mixture(i)),
  lapply(seq_len(nrow(single_jobs)), function(i) function() run_single(i)),
  lapply(seq_len(nrow(sum_jobs)), function(i) function() run_sum(i))
)
done <- parallel::mclapply(
  all_jobs,
  function(job) job(),
  mc.cores = cores,
  mc.preschedule = FALSE
)
failed <- vapply(done, inherits, TRUE, "try-error")
if (any(failed)) {
  stop(done[failed][[1L]])
}
part <- rep(
  c("mixture", "single", "summed"),
  c(nrow(jobs), nrow(single_jobs), nrow(sum_jobs))
)
mixture <- do.call(rbind, done[part == "mixture"])
single <- do.call(rbind, done[part == "single"])
summed <- do.call(rbind, done[part == "summed"])

options(width = 200)
for (name in c("blank", "calibration", "single", "mixture", "summed")) {
  value <- get(name)
  number <- vapply(value, is.double, TRUE)
  value[number] <- lapply(value[number], signif, 4)
  write.csv(
    value,
    file.path(out_dir, paste0("aldehydes-", name, ".csv")),
    row.names = FALSE
  )
  cat("\n", name, "\n")
  print(value, row.names = FALSE)
}
