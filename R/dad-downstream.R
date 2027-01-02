# ==============================================================================
# DAD components into correspondence, dataset refinement and calibration
# ==============================================================================

#' Turn DAD components into observations for run-to-run matching
#'
#' Returns one row per component in the form [measure_correspondence()] takes.
#' Components of a result that is not usable do not pass as numbers: by default
#' their area, height and width are left out, with a warning.
#'
#' @param x A result of [measure_dad_deconvolve()], [measure_dad_process()] or
#'   [measure_dad_batch()].
#' @param response_wavelength Wavelength at which to report area and height. The
#'   default is the one each component was reported at. Areas of one compound can
#'   only be compared between runs at the same wavelength.
#' @param unresolved What to do with components whose result is not usable:
#'   `"withhold"` keeps the row with its retention time and spectrum, so that it
#'   can be matched and does not look absent; `"exclude"` drops the row;
#'   `"error"` stops.
#' @param method_id Optional name of the chromatographic method.
#'
#' @return A tibble with `run_id`, `feature_id` (window and component),
#'   `location`, `width`, `area`, `height`, `record_level`
#'   (`"deconvolved_component"`), `polarity`, `method_id`, `detector_id`,
#'   `source_id`, `source_sha256`, `uv_spectrum` and `ms_spectrum`. The last is
#'   the MS1 scan nearest the apex. It is empty when the acquisition has none or
#'   does not declare the clock offsets of both detectors. Further columns
#'   lead back to the evidence: `window_id`, `window_start`, `window_end`,
#'   `component_id`, `status`, `usable`, `response_wavelength`, `area_low`,
#'   `area_high`, `raw_first_row`, `raw_apex_row`, `raw_last_row`,
#'   `array_sha256`, `engine` and `engine_version`.
#' @seealso [measure_dad_refine()], [measure_dad_quantify()]
#' @family dad-analysis
#' @examples
#' times <- seq(0, 4, by = 0.02)
#' wavelengths <- seq(220, 320, by = 4)
#' make_run <- function(shift) {
#'   list(
#'     data = outer(dnorm(times, 1.8 + shift, 0.08), dnorm(wavelengths, 250, 12)) +
#'       outer(dnorm(times, 2.2 + shift, 0.08), dnorm(wavelengths, 280, 12)),
#'     times = times, wavelengths = wavelengths
#'   )
#' }
#' batch <- measure_dad_batch(
#'   list(a = make_run(0), b = make_run(0.03)),
#'   measure_dad_settings(
#'     windows = data.frame(start = 1, end = 3),
#'     deconvolve = list(shape = "gaussian", response_wavelength = 264)
#'   )
#' )
#' observations <- measure_dad_observations(batch)
#' observations[c("run_id", "feature_id", "location", "area", "status")]
#' measure_correspondence(observations, min_uv_cosine = 0.98)
#' @export
measure_dad_observations <- function(
  x,
  response_wavelength = NULL,
  unresolved = c("withhold", "exclude", "error"),
  method_id = NULL
) {
  unresolved <- rlang::arg_match(unresolved)
  rlang::check_number_decimal(response_wavelength, allow_null = TRUE)
  rlang::check_string(method_id, allow_null = TRUE, allow_empty = FALSE)
  fits <- .dad_collect_fits(x)
  out <- dplyr::bind_rows(lapply(fits, function(f) {
    .dad_observe(f$fit, f$window_id, response_wavelength, method_id)
  }))
  if (nrow(out) == 0L) {
    cli::cli_abort("{.arg x} holds no components.")
  }
  if (anyNA(out$run_id)) {
    cli::cli_abort(
      "Every run needs a {.arg run_id}; set it in {.fn measure_dad_prepare}."
    )
  }
  key <- c("run_id", "feature_id")
  if (anyDuplicated(out[key])) {
    cli::cli_abort("Two components share a run and feature ID.")
  }
  bad <- !out$usable
  if (!any(bad)) {
    return(out)
  }
  counts <- table(out$status[bad])
  text <- paste0(names(counts), ": ", counts)
  if (unresolved == "error") {
    cli::cli_abort(
      c("{sum(bad)} component{?s} {?is/are} not usable.", i = "{text}"),
      class = "measure_dad_unresolved"
    )
  }
  if (unresolved == "exclude") {
    cli::cli_warn(
      c(
        "Left out {sum(bad)} component{?s} that {?is/are} not usable.",
        i = "{text}"
      ),
      class = "measure_dad_unresolved"
    )
    if (all(bad)) {
      cli::cli_abort("No usable component is left.")
    }
    return(out[!bad, ])
  }
  cli::cli_warn(
    c(
      "Withheld the area, height and width of {sum(bad)} component{?s} that {?is/are} not usable.",
      i = "{text}"
    ),
    class = "measure_dad_unresolved"
  )
  out[bad, c("area", "height", "area_low", "area_high", "width")] <- NA_real_
  out
}

.dad_collect_fits <- function(x, call = rlang::caller_env()) {
  if (inherits(x, "measure_dad_deconvolution")) {
    return(list(list(fit = x, window_id = NA_character_)))
  }
  runs <- if (inherits(x, "measure_dad_run")) {
    list(x)
  } else if (inherits(x, "measure_dad_batch")) {
    unname(x$runs)
  } else {
    cli::cli_abort(
      "{.arg x} must be a deconvolved DAD result, run or batch.",
      call = call
    )
  }
  unlist(
    lapply(runs, function(run) {
      lapply(names(run$results), function(id) {
        list(fit = run$results[[id]], window_id = id)
      })
    }),
    recursive = FALSE
  )
}

.dad_observe <- function(fit, window_id, response_wavelength, method_id) {
  k <- fit$n_components
  parts <- fit$components
  waves <- fit$wavelengths
  at <- parts$response_wavelength
  if (!is.null(response_wavelength) && k > 0L) {
    near <- which.min(abs(waves - response_wavelength))
    step <- if (length(waves) > 1L) max(diff(waves)) else 0
    if (abs(waves[near] - response_wavelength) > max(step, 1e-9)) {
      cli::cli_abort(
        "{.arg response_wavelength} ({response_wavelength}) is outside the analyzed wavelengths."
      )
    }
    # From the profiles, because a component can be zero at the first channel.
    parts[c("area", "height", "area_low", "area_high")] <-
      .dad_responses_at(fit, near)
    at <- rep(waves[near], k)
  }
  source <- fit$signal$source
  ms <- lapply(parts$component_id, function(id) .dad_ms_match(fit, id))
  width <- parts$fwhm
  width[!is.finite(width) | width <= 0] <- NA_real_
  tibble::tibble(
    run_id = rep(source$run_id, k),
    feature_id = if (is.na(window_id)) {
      parts$component_id
    } else {
      sprintf("%s:%s", rep(window_id, k), parts$component_id)
    },
    location = parts$apex_time,
    width = width,
    area = parts$area,
    height = parts$height,
    record_level = "deconvolved_component",
    polarity = vapply(ms, `[[`, "", "polarity"),
    method_id = method_id %||% NA_character_,
    detector_id = source$detector_id,
    source_id = source$source_id,
    source_sha256 = source$source_sha256,
    uv_spectrum = lapply(seq_len(k), function(j) {
      new_measure_tbl(location = waves, value = unname(fit$spectra[j, ]))
    }),
    ms_spectrum = lapply(ms, `[[`, "spectrum"),
    window_id = window_id,
    window_start = fit$times[1L],
    window_end = fit$times[length(fit$times)],
    component_id = parts$component_id,
    status = fit$status,
    usable = fit$usable,
    response_wavelength = at,
    area_low = parts$area_low,
    area_high = parts$area_high,
    raw_first_row = parts$raw_first_row,
    raw_apex_row = parts$raw_apex_row,
    raw_last_row = parts$raw_last_row,
    array_sha256 = fit$signal$raw$sha256,
    engine = fit$engine$name,
    engine_version = fit$engine$version
  )
}

#' Area, height and area range of every component at one wavelength channel
#' @noRd
.dad_responses_at <- function(fit, channel) {
  response <- unname(fit$spectra[, channel])
  area <- unname(fit$wavelength_areas[, channel])
  top <- vapply(
    seq_len(fit$n_components),
    function(j) .dad_peak_shape(fit$times, fit$profiles[, j])$height,
    numeric(1)
  )
  C <- unname(fit$profiles)
  S <- unname(fit$spectra)
  range <- .dad_area_range(
    C,
    S,
    drop(crossprod(.trapezoid_weights(fit$times), C)),
    .dad_response_at(S, rep(channel, nrow(S))),
    unname(fit$purity$noise_sd),
    fit$settings$max_overlap
  )
  list(area, top * response, range$low, range$high)
}

#' The one MS1 scan under a component, when there is exactly one candidate
#' @noRd
.dad_ms_match <- function(fit, id) {
  none <- list(polarity = NA_character_, spectrum = NULL)
  ms <- fit$ms_evidence
  if (is.null(ms)) {
    return(none)
  }
  # With an undeclared clock offset the scan may belong to another component.
  hit <- which(
    ms$component_id == id &
      ms$ms_level %in% 1L &
      ms$within_peak &
      ms$offset_known
  )
  if (length(hit) != 1L) {
    return(none)
  }
  list(polarity = ms$polarity[hit], spectrum = ms$ms_spectrum[[hit]])
}

#' Refit a batch with one spectrum per compound
#'
#' Runs that hold the same compound should show the same spectrum for it.
#' `measure_dad_refine()` averages the spectra along each track of a
#' correspondence, weighted by area, and refits every usable window with those
#' spectra held fixed.
#'
#' @param batch A result of [measure_dad_batch()].
#' @param correspondence A [measure_correspondence()] built from
#'   [measure_dad_observations()] of the same batch.
#' @param revision Name of the new assignment revision. It must not have been
#'   used before.
#' @param min_runs Fewest usable runs in a track before its common spectrum is
#'   used.
#' @param min_cosine A component whose own spectrum is less similar than this to
#'   the common one contradicts its assignment. It is taken out of the track.
#' @param response_wavelength The `response_wavelength` given to
#'   [measure_dad_observations()] when the correspondence was built, or `NULL` if
#'   none was. The areas of the correspondence must match the batch at this
#'   wavelength.
#'
#' @details
#' Only usable windows take part, and only when every component of the window is
#' in a track with a common spectrum. An unresolved window stays unresolved: a
#' spectrum from other runs does not show how many components it has.
#'
#' The refit replaces the first fit when its residual is at most
#' `max_noise_ratio` times the noise, or at most 10% larger than before.
#' Otherwise the first fit stays, and `changes` says so.
#'
#' The earlier correspondence is not changed. The new one has the new revision
#' and a history row for every component whose area or track changed.
#'
#' @return A `measure_dad_refinement`: `batch` and `correspondence`, both
#'   updated, `observations` of the new batch, `spectra` (one common spectrum per
#'   track) and `changes` (one row per component, with the area before and after
#'   and the outcome).
#' @family dad-analysis
#' @examples
#' times <- seq(0, 4, by = 0.02)
#' wavelengths <- seq(220, 320, by = 4)
#' set.seed(1)
#' make_run <- function(amount) {
#'   list(
#'     data = amount *
#'       outer(dnorm(times, 1.8, 0.08), dnorm(wavelengths, 250, 12)) +
#'       outer(dnorm(times, 2.2, 0.08), dnorm(wavelengths, 280, 12)) +
#'       rnorm(length(times) * length(wavelengths), sd = 2e-4),
#'     times = times, wavelengths = wavelengths
#'   )
#' }
#' batch <- measure_dad_batch(
#'   list(a = make_run(1), b = make_run(0.3)),
#'   measure_dad_settings(
#'     windows = data.frame(start = 1, end = 3),
#'     deconvolve = list(shape = "gaussian", response_wavelength = 264)
#'   )
#' )
#' tracks <- measure_correspondence(measure_dad_observations(batch))
#' refined <- measure_dad_refine(batch, tracks, revision = "refined-1")
#' refined$changes
#' @export
measure_dad_refine <- function(
  batch,
  correspondence,
  revision,
  min_runs = 2L,
  min_cosine = 0.98,
  response_wavelength = NULL
) {
  if (!inherits(batch, "measure_dad_batch")) {
    cli::cli_abort("{.arg batch} must come from {.fn measure_dad_batch}.")
  }
  .correspondence_check(correspondence)
  rlang::check_string(revision, allow_empty = FALSE)
  rlang::check_number_whole(min_runs, min = 2)
  rlang::check_number_decimal(min_cosine, min = 0, max = 1)
  rlang::check_number_decimal(response_wavelength, allow_null = TRUE)
  history <- correspondence$history
  parent <- correspondence$method$assignment_revision
  if (
    revision %in%
      c(
        parent,
        history$revision,
        history$parent_revision,
        correspondence$assignments$assignment_revision
      )
  ) {
    cli::cli_abort("{.arg revision} {.val {revision}} has already been used.")
  }

  fits <- Filter(function(f) f$fit$usable, .dad_collect_fits(batch))
  waves <- unique(lapply(fits, function(f) f$fit$wavelengths))
  if (length(waves) > 1L) {
    cli::cli_abort(
      "The runs have different wavelength grids. Resample them in {.fn measure_dad_prepare} first."
    )
  }
  parts <- dplyr::bind_rows(lapply(seq_along(fits), function(i) {
    fit <- fits[[i]]$fit
    k <- fit$n_components
    tibble::tibble(
      index = i,
      component = seq_len(k),
      run_id = rep(fit$signal$source$run_id, k),
      feature_id = sprintf(
        "%s:%s",
        fits[[i]]$window_id,
        fit$components$component_id
      ),
      weight = fit$components$total_area,
      spectrum = lapply(seq_len(k), function(j) unname(fit$spectra[j, ]))
    )
  }))
  if (nrow(parts) == 0L) {
    cli::cli_abort("The batch has no usable result to refine.")
  }
  key <- c("run_id", "feature_id")
  hit <- vctrs::vec_match(parts[key], correspondence$assignments[key])
  if (anyNA(hit)) {
    cli::cli_abort(
      "{.arg correspondence} does not hold every usable component of {.arg batch}."
    )
  }
  parts$track_id <- correspondence$assignments$track_id[hit]
  observe <- function(batch) {
    out <- withCallingHandlers(
      measure_dad_observations(
        batch,
        response_wavelength = response_wavelength
      ),
      measure_dad_unresolved = function(w) rlang::cnd_muffle(w)
    )
    from <- vctrs::vec_match(out[key], correspondence$assignments[key])
    out$method_id <- correspondence$assignments$method_id[from]
    out
  }
  # Refined areas go next to the areas that stay, so both need one wavelength.
  seen <- observe(batch)
  parts$area_before <- seen$area[vctrs::vec_match(parts[key], seen[key])]
  held <- correspondence$assignments$area[hit]
  if (!isTRUE(all.equal(held, parts$area_before))) {
    cli::cli_abort(c(
      "The areas of {.arg correspondence} do not match {.arg batch}.",
      i = "Give {.arg response_wavelength} the value used in {.fn measure_dad_observations}."
    ))
  }

  # Common spectra. Take out the worst contradicting member, one at a time.
  common <- list()
  parts$cosine <- NA_real_
  parts$contradicts <- FALSE
  for (track in unique(stats::na.omit(parts$track_id))) {
    members <- which(parts$track_id == track)
    while (length(members) >= min_runs) {
      total <- Reduce(
        `+`,
        Map(`*`, parts$spectrum[members], parts$weight[members])
      )
      total <- total / sqrt(sum(total^2))
      own <- vapply(
        parts$spectrum[members],
        function(s) sum(s * total) / sqrt(sum(s^2)),
        numeric(1)
      )
      parts$cosine[members] <- own
      if (min(own) >= min_cosine) {
        common[[track]] <- total
        break
      }
      # Two members that disagree do not show which one is wrong.
      if (length(members) == 2L) {
        break
      }
      out <- members[which.min(own)]
      parts$contradicts[out] <- TRUE
      members <- setdiff(members, out)
    }
  }

  parts$outcome <- "kept: no common spectrum"
  for (i in seq_along(fits)) {
    rows <- which(parts$index == i)
    old <- fits[[i]]$fit
    tracks <- parts$track_id[rows]
    if (any(parts$contradicts[rows])) {
      parts$outcome[rows] <- "kept: a spectrum contradicts its track"
      next
    }
    if (anyNA(tracks) || !all(tracks %in% names(common))) {
      next
    }
    new <- .dad_refit(old, do.call(rbind, common[tracks]), revision)
    if (is.null(new)) {
      parts$outcome[rows] <- "kept: the common spectra fit worse"
      next
    }
    parts$outcome[rows] <- "refined"
    batch$runs[[old$signal$source$run_id]]$results[[fits[[i]]$window_id]] <- new
  }
  parts$outcome[parts$contradicts] <- "removed from its track"

  for (id in names(batch$runs)) {
    run <- batch$runs[[id]]
    if (length(run$results) == 0L) {
      next
    }
    done <- dplyr::bind_rows(lapply(names(run$results), function(w) {
      .dad_summary_row(id, w, run$results[[w]])
    }))
    at <- match(done$window_id, run$summary$window_id)
    run$summary[at, ] <- done
    batch$runs[[id]] <- run
    at <- vctrs::vec_match(
      done[c("run_id", "window_id")],
      batch$summary[c("run_id", "window_id")]
    )
    batch$summary[at, ] <- done
  }
  observations <- observe(batch)
  parts$area_after <- observations$area[
    vctrs::vec_match(parts[key], observations[key])
  ]
  correspondence <- .dad_revise_tracks(
    correspondence,
    parts[parts$contradicts, ],
    parts[parts$outcome == "refined", ],
    observations,
    revision
  )
  structure(
    list(
      batch = batch,
      correspondence = correspondence,
      observations = observations,
      spectra = tibble::tibble(
        track_id = names(common),
        uv_spectrum = unname(lapply(common, function(s) {
          new_measure_tbl(location = waves[[1L]], value = s)
        }))
      ),
      changes = parts[c(
        "run_id",
        "feature_id",
        "track_id",
        "cosine",
        "area_before",
        "area_after",
        "outcome"
      )],
      revision = revision
    ),
    class = "measure_dad_refinement"
  )
}

#' Refit one result with fixed spectra, or NULL when that fits clearly worse
#' @noRd
.dad_refit <- function(x, S, revision) {
  settings <- x$settings
  D <- x$signal$matrix
  # Without a shape the refit is one non-negative solve, the same for any engine.
  shape_free <- settings$profile_refinement == "nonnegative"
  fit <- tryCatch(
    if (settings$engine == "mocca2" && !shape_free) {
      .mocca2_refit(D, S, x$profiles, settings$shape)
    } else {
      .dad_refit_native(
        D,
        x$times,
        S,
        if (shape_free) NA_character_ else settings$shape,
        x$profiles,
        settings$max_iter,
        settings$tol,
        unimodality = settings$method == "mcr_als" &&
          isTRUE(settings$unimodality)
      )
    },
    error = function(e) NULL
  )
  if (is.null(fit) || !isTRUE(fit$converged)) {
    return(NULL)
  }
  norms <- sqrt(rowSums(fit$S^2))
  if (any(!is.finite(norms) | norms <= 0) || !all(is.finite(fit$C))) {
    return(NULL)
  }
  fit$S <- fit$S / norms
  fit$C <- sweep(fit$C, 2L, norms, `*`)
  fit$common_spectra <- revision
  # The refit takes the place of the first fit, so a later look at this count
  # shows the same numbers.
  at <- match(fit$k, x$candidates$n_components)
  row <- .dad_candidate_row(
    fit,
    x$signal,
    unname(x$purity$noise_sd),
    settings
  )
  x$candidates[at, names(row)] <- row
  x$candidate_fits[[at]] <- fit
  new <- .dad_rebuild(x, fit)
  limit <- max(settings$max_noise_ratio, 1.1 * x$noise_ratio)
  if (new$usable && new$noise_ratio <= limit) new
}

#' Apply the changes of a refinement as one new correspondence revision
#' @noRd
.dad_revise_tracks <- function(
  correspondence,
  removed,
  refined,
  observations,
  revision
) {
  parent <- correspondence$method$assignment_revision
  if (nrow(removed) > 0L) {
    correspondence <- measure_correspondence_revise(
      correspondence,
      "unassign",
      revision = revision,
      run_ids = removed$run_id,
      feature_ids = removed$feature_id,
      reason = "Its DAD spectrum contradicts the common spectrum of the track"
    )
  }
  key <- c("run_id", "feature_id")
  asg <- correspondence$assignments
  at <- vctrs::vec_match(refined[key], asg[key])
  if (length(at) > 0L) {
    from <- vctrs::vec_match(refined[key], observations[key])
    before <- asg[at, ]
    values <- c("location", "width", "area", "height", "uv_spectrum")
    for (column in intersect(values, names(asg))) {
      values <- asg[[column]]
      values[at] <- observations[[column]][from]
      asg[[column]] <- values
    }
    asg$assignment_revision[at] <- revision
    correspondence$history <- dplyr::bind_rows(
      correspondence$history,
      tibble::tibble(
        revision = revision,
        parent_revision = parent,
        previous_assignment_revision = before$assignment_revision,
        action = "refine",
        run_id = before$run_id,
        feature_id = before$feature_id,
        previous_track_id = before$track_id,
        new_track_id = before$track_id,
        previous_analyte_label = before$analyte_label,
        new_analyte_label = before$analyte_label,
        previous_reference_analyte_id = before$reference_analyte_id,
        new_reference_analyte_id = before$reference_analyte_id,
        previous_status = before$assignment_status,
        new_status = before$assignment_status,
        previous_record_level = before$record_level,
        new_record_level = before$record_level,
        previous_conflict_flag = before$conflict_flag,
        new_conflict_flag = before$conflict_flag,
        reason = paste0(
          "Common-spectrum refit: area ",
          signif(before$area, 6),
          " to ",
          signif(asg$area[at], 6)
        )
      )
    )
  }
  correspondence$assignments <- asg
  correspondence$tracks <- .summarize_correspondence_tracks(asg, revision)
  correspondence$matrix <- .build_correspondence_matrix(
    assignments = asg,
    tracks = correspondence$tracks,
    edges = correspondence$edges,
    all_runs = unique(asg$run_id),
    assignment_revision = revision
  )
  correspondence$method$assignment_revision <- revision
  correspondence
}

#' @export
print.measure_dad_refinement <- function(x, ...) {
  cat("<measure_dad_refinement> ", x$revision, "\n", sep = "")
  print(x$changes)
  invisible(x)
}

#' Calibrate and quantify one DAD track
#'
#' Takes the integrated responses of one track, fits a calibration to the
#' standards, and predicts the other runs. It works with an external standard or,
#' with `internal_standard`, with the ratio to a second track. Responses and
#' concentrations are kept in separate tables.
#'
#' @param correspondence A [measure_correspondence()] built from `observations`.
#' @param observations A result of [measure_dad_observations()].
#' @param track_id The track to quantify.
#' @param manifest A data frame with one row per run to use, which may be only
#'   some of the runs in `correspondence`: `run_id`, `sample_type`
#'   (`"standard"` marks the calibration runs), `nominal_conc`, and optionally
#'   `internal_standard_conc`.
#' @param internal_standard Optional track of the internal standard. The response
#'   is then the analyte response divided by that of the internal standard, and
#'   multiplied by `internal_standard_conc` if the manifest has it.
#' @param response `"area"` or `"height"`.
#' @param ... Further arguments for [measure_calibration_fit()], such as `model`
#'   or `weights`.
#' @param conc_unit,revision Concentration unit and name of the calibration.
#'
#' @details
#' A response counts only when its DAD result is usable and its track assignment
#' is settled. Otherwise `outcome` says why there is no number. A standard without
#' a usable response is left out of the calibration with a warning. At least three
#' standard levels are needed.
#'
#' @return A `measure_dad_quantitation`, a list with
#'
#'   * `responses`: one row per run with `response`, `internal_response`,
#'     `calibration_response`, `response_wavelength`, `status` and `outcome`.
#'   * `calibration`: the [measure_calibration_fit()] result.
#'   * `results`: one row per run with `estimated_conc`, `reported_conc` and
#'     `outcome`. `reported_conc` is given only when `outcome` is `"ok"`.
#' @seealso [measure_correspondence_quantify()] applies a calibration you
#'   already have.
#' @family dad-analysis
#' @examples
#' times <- seq(0, 4, by = 0.02)
#' wavelengths <- seq(220, 320, by = 4)
#' make_run <- function(conc) {
#'   list(
#'     data = conc * outer(dnorm(times, 2, 0.08), dnorm(wavelengths, 260, 12)),
#'     times = times, wavelengths = wavelengths
#'   )
#' }
#' batch <- measure_dad_batch(
#'   lapply(c(s1 = 1, s2 = 2, s3 = 4, unknown = 3), make_run),
#'   measure_dad_settings(
#'     windows = data.frame(start = 1, end = 3),
#'     deconvolve = list(shape = "gaussian", response_wavelength = 260)
#'   )
#' )
#' observations <- measure_dad_observations(batch)
#' tracks <- measure_correspondence(observations)
#' measure_dad_quantify(
#'   tracks, observations, tracks$tracks$track_id[1],
#'   manifest = data.frame(
#'     run_id = c("s1", "s2", "s3", "unknown"),
#'     sample_type = c("standard", "standard", "standard", "unknown"),
#'     nominal_conc = c(1, 2, 4, NA)
#'   ),
#'   conc_unit = "mg/L"
#' )
#' @export
measure_dad_quantify <- function(
  correspondence,
  observations,
  track_id,
  manifest,
  internal_standard = NULL,
  response = c("area", "height"),
  ...,
  conc_unit = NULL,
  revision = NULL
) {
  .correspondence_check(correspondence)
  rlang::check_string(track_id, allow_empty = FALSE)
  rlang::check_string(internal_standard, allow_null = TRUE, allow_empty = FALSE)
  response <- rlang::arg_match(response)
  rlang::check_data_frame(observations)
  needed <- c(
    "run_id",
    "feature_id",
    "status",
    "usable",
    "response_wavelength",
    "window_start",
    "window_end"
  )
  if (!all(needed %in% names(observations))) {
    cli::cli_abort(
      "{.arg observations} must come from {.fn measure_dad_observations}."
    )
  }
  rlang::check_data_frame(manifest)
  needed <- c("run_id", "sample_type", "nominal_conc")
  if (!all(needed %in% names(manifest))) {
    cli::cli_abort("{.arg manifest} needs {.field {needed}}.")
  }
  if (anyNA(manifest$run_id) || anyDuplicated(manifest$run_id)) {
    cli::cli_abort("{.field manifest$run_id} must be unique.")
  }
  if (identical(track_id, internal_standard)) {
    cli::cli_abort("The internal standard must be another track.")
  }

  runs <- as.character(manifest$run_id)
  main <- .dad_track_response(
    correspondence,
    observations,
    track_id,
    runs,
    response
  )
  responses <- tibble::tibble(
    run_id = runs,
    sample_type = as.character(manifest$sample_type),
    nominal_conc = as.double(manifest$nominal_conc),
    track_id = track_id,
    feature_id = main$feature_id,
    status = main$status,
    response_type = response,
    response_wavelength = main$wavelength,
    response = main$value,
    internal_standard = internal_standard %||% NA_character_,
    internal_response = NA_real_,
    calibration_response = main$value,
    outcome = main$outcome
  )
  if (!is.null(internal_standard)) {
    inner <- .dad_track_response(
      correspondence,
      observations,
      internal_standard,
      runs,
      response
    )
    amount <- as.double(
      manifest$internal_standard_conc %||% rep(1, length(runs))
    )
    good <- inner$outcome == "ok" & is.finite(amount) & inner$value > 0
    responses$internal_response <- inner$value
    responses$calibration_response <- ifelse(
      good,
      main$value / inner$value * amount,
      NA_real_
    )
    trouble <- responses$outcome == "ok" & !good
    responses$outcome[trouble] <- ifelse(
      inner$outcome[trouble] == "ok",
      "internal_standard_invalid",
      paste0("internal_standard_", inner$outcome[trouble])
    )
  }

  standard <- responses$sample_type == "standard" &
    is.finite(responses$nominal_conc)
  used <- standard & responses$outcome == "ok"
  if (any(standard & !used)) {
    left <- responses[standard & !used, ]
    cli::cli_warn(
      c(
        "Left {nrow(left)} standard{?s} out of the calibration.",
        i = "{paste0(left$run_id, ' (', left$outcome, ')')}"
      ),
      class = "measure_dad_standard_excluded"
    )
  }
  check_levels <- function(levels, call = rlang::caller_env()) {
    levels <- unique(levels)
    if (length(levels) < 3L) {
      cli::cli_abort(
        "A calibration needs usable responses at 3 or more levels; there {?is/are} {length(levels)}.",
        class = "measure_dad_too_few_standards",
        call = call
      )
    }
    levels
  }
  check_levels(responses$nominal_conc[used])
  calibration <- measure_calibration_fit(
    responses[used, c("run_id", "nominal_conc", "calibration_response")],
    calibration_response ~ nominal_conc,
    ...,
    conc_unit = conc_unit,
    revision = revision
  )
  # `outlier_action = "remove"` can take standards away, and with them the range.
  levels <- check_levels(calibration$data$nominal_conc)
  estimate <- rep(NA_real_, length(runs))
  ok <- responses$outcome == "ok"
  if (any(ok)) {
    estimate[ok] <- measure_calibration_predict(
      calibration,
      responses[ok, "calibration_response"]
    )$.pred_conc
  }
  lowest <- min(levels[levels > 0])
  highest <- max(levels)
  outcome <- responses$outcome
  # A fitted standard defines the range, so its estimate cannot fall outside it.
  check <- ok & !runs %in% calibration$data$run_id
  outcome[which(check & estimate < lowest)] <- "below_lloq"
  outcome[which(check & estimate > highest)] <- "above_uloq"
  outcome[ok & !is.finite(estimate)] <- "not_quantified"
  structure(
    list(
      responses = responses,
      calibration = calibration,
      results = tibble::tibble(
        run_id = runs,
        sample_type = responses$sample_type,
        track_id = track_id,
        nominal_conc = responses$nominal_conc,
        estimated_conc = estimate,
        reported_conc = ifelse(outcome == "ok", estimate, NA_real_),
        conc_unit = conc_unit %||% NA_character_,
        lloq = lowest,
        uloq = highest,
        outcome = outcome,
        calibration_revision = calibration$revision %||% NA_character_,
        correspondence_revision = correspondence$method$assignment_revision
      )
    ),
    class = "measure_dad_quantitation"
  )
}

.dad_track_response <- function(
  correspondence,
  observations,
  track_id,
  runs,
  response,
  call = rlang::caller_env()
) {
  if (!track_id %in% correspondence$tracks$track_id) {
    cli::cli_abort("Track {.val {track_id}} was not found.", call = call)
  }
  known <- runs %in% correspondence$assignments$run_id
  out <- tibble::tibble(
    feature_id = rep(NA_character_, length(runs)),
    status = NA_character_,
    wavelength = NA_real_,
    value = NA_real_,
    # A run without any observation may have failed, so it is not "missing".
    outcome = "no_observations"
  )
  if (!any(known)) {
    return(out)
  }
  # The track is checked against every run; the manifest may select some.
  every <- unique(correspondence$assignments$run_id)
  track <- .correspondence_track(correspondence, track_id, every)
  at <- match(runs[known], every)
  hit <- track$hit[at, , drop = FALSE]
  found <- track$status[at]
  from <- vctrs::vec_match(
    tibble::tibble(run_id = runs[known], feature_id = hit$feature_id),
    observations[c("run_id", "feature_id")]
  )
  from[is.na(hit$feature_id)] <- NA_integer_
  seen <- observations[from, ]
  value <- hit[[response]]
  matches <- is.na(from) |
    vctrs::vec_equal(value, seen[[response]], na_equal = TRUE)
  if (any(found == "observed" & is.na(from)) || !all(matches)) {
    cli::cli_abort(
      "{.arg correspondence} was not built from {.arg observations}.",
      call = call
    )
  }
  outcome <- rep("ok", sum(known))
  outcome[!is.finite(value)] <- "not_quantified"
  outcome[!is.na(from) & !seen$usable] <- "not_usable"
  outcome[found == "missing"] <- "missing_peak"
  outcome[found == "unresolved"] <- "unresolved_assignment"
  # The peak may be there, inside a window that could not be resolved.
  center <- correspondence$tracks$mean_location[
    correspondence$tracks$track_id == track_id
  ]
  hidden <- observations$run_id[
    !observations$usable &
      observations$window_start <= center &
      observations$window_end >= center
  ]
  outcome[outcome == "missing_peak" & runs[known] %in% hidden] <-
    "unresolved_window"
  good <- outcome == "ok"
  if (length(unique(seen$response_wavelength[good])) > 1L) {
    cli::cli_abort(
      c(
        "Track {.val {track_id}} has responses at different wavelengths.",
        i = "Set {.arg response_wavelength} in {.fn measure_dad_observations}."
      ),
      call = call
    )
  }
  out$feature_id[known] <- hit$feature_id
  out$status[known] <- seen$status
  out$wavelength[known] <- seen$response_wavelength
  out$value[known] <- ifelse(good, value, NA_real_)
  out$outcome[known] <- outcome
  out
}

#' @export
print.measure_dad_quantitation <- function(x, ...) {
  cat("<measure_dad_quantitation>\n")
  inner <- x$responses$internal_standard[1L]
  cat(
    "  Calibration: ",
    if (is.na(inner)) {
      "external standard"
    } else {
      paste("internal standard", inner)
    },
    ", ",
    nrow(x$calibration$data),
    " standards\n",
    sep = ""
  )
  print(x$results[c(
    "run_id",
    "sample_type",
    "nominal_conc",
    "reported_conc",
    "conc_unit",
    "outcome"
  )])
  invisible(x)
}

#' @export
tidy.measure_dad_quantitation <- function(
  x,
  type = c("results", "responses"),
  ...
) {
  x[[rlang::arg_match(type)]]
}
