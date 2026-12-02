# ==============================================================================
# Multi-Window Batch Integrals & Stoichiometric Reaction Metrics
#
# Separates uncalibrated peak integrals, internal-standard-relative integrals,
# and channel-specific area fractions as explicit result types, and computes
# reaction conversion, selectivity, and analytical yield only when declared
# starting amounts, stoichiometry, and calibration or response factors exist.
# ==============================================================================

#' Compute typed peak integrals across a scalar chromatography batch
#'
#' `measure_batch_integrals()` extracts peak integrals across one or more
#' declared retention windows from a scalar [measure_record()] and returns an
#' explicitly typed result:
#' - `"uncalibrated_integral"`: raw integrated peak areas per `(injection_id, analyte)`.
#' - `"istd_relative_integral"`: response ratio `area / istd_area` relative to
#'   a declared internal-standard window (`istd_window`).
#' - `"channel_area_fraction"`: detector-channel area fraction `area / denominator`
#'   and area percentage (`100 * area_fraction`).
#'
#' None of these three result types represents a calibrated concentration,
#' molar fraction, or verified chemical purity. Retention-time window matching
#' assigns peaks strictly by declared window membership. Missing peaks,
#' coeluting/interfering peaks, missing/interfered internal standards, and
#' non-positive denominators are reported as explicit outcomes rather than
#' silently coerced to zero.
#'
#' @param record A [measure_record()] containing one scalar chromatogram per
#'   injection on the target channel.
#' @param windows Named list of length-2 finite numeric vectors `c(min, max)`
#'   declaring pairwise disjoint analyte retention windows (`min < max`).
#' @param result_type Explicit result type: `"uncalibrated_integral"` (default),
#'   `"istd_relative_integral"`, or `"channel_area_fraction"`.
#' @param manifest Optional data frame selecting and ordering injections, with
#'   required column `injection_id` and optional columns `batch_order`,
#'   `injection_type`, and `dilution_factor`. When `NULL` (default), all curves
#'   on `channel_id` are processed in record order with `dilution_factor = 1`.
#' @param channel_id Optional channel ID when `record` has multiple channels.
#'   Required if `record$channels` has more than one row.
#' @param istd_window Optional length-2 finite numeric vector `c(min, max)`
#'   defining an internal-standard window disjoint from all analyte `windows`.
#'   Required when `result_type = "istd_relative_integral"`; disallowed for
#'   other result types.
#' @param istd_name Optional single non-empty string naming the internal
#'   standard (defaults to `"istd"` when `result_type = "istd_relative_integral"`).
#' @param fraction_denominator Denominator convention when
#'   `result_type = "channel_area_fraction"`: `"all_detected_peaks"` (default,
#'   sum of positive areas across all detected peaks in the injection) or
#'   `"declared_windows"` (sum of unique areas across `windows`, flagged as
#'   `"ambiguous_denominator"` if any declared window has multiple peaks).
#' @param peak_algorithm Peak detection algorithm passed to
#'   [step_measure_peaks_detect()]. Default `"prominence"`.
#' @param min_height Minimum peak height passed to [step_measure_peaks_detect()].
#' @param min_prominence Minimum peak prominence passed to
#'   [step_measure_peaks_detect()].
#' @param min_distance Minimum peak distance passed to
#'   [step_measure_peaks_detect()].
#' @param algorithm_params Optional list of algorithm-specific parameters passed
#'   to [step_measure_peaks_detect()].
#' @param integration_method Integration rule passed to
#'   [step_measure_peaks_integrate()]: `"trapezoid"` (default) or `"simpson"`.
#' @param baseline Peak baseline convention passed to
#'   [step_measure_peaks_integrate()]: `"local"` (default), `"none"`, or
#'   `"global"`.
#'
#' @return A `measure_batch_integrals` object with components:
#'   - `results`: Per-`(injection_id, analyte)` tibble with explicit
#'     `result_type`, `value`, `value_unit`, peak metrics, `outcome`, and
#'     record/source-row provenance.
#'   - `candidates`: In-window candidate peak diagnostics across all declared
#'     windows.
#'   - `peaks`: All detected peaks across injections.
#'   - `method`: Named list of declared parameters, `result_type`, units, and
#'     source SHA-256 digests.
#'
#' @seealso [measure_quantify_batch()], [measure_reaction_metrics()],
#'   [measure_record_curves()]
#'
#' @examples
#' path <- system.file(
#'   "extdata",
#'   "lc_batch_control.csv",
#'   package = "measure",
#'   mustWork = TRUE
#' )
#' cols <- c(
#'   sample_id = "sample_id",
#'   injection_id = "injection_id",
#'   channel_id = "channel_id",
#'   channel_name = "channel_name",
#'   curve_id = "curve_id",
#'   axis_name = "axis_name",
#'   axis_unit = "axis_unit",
#'   value_name = "value_name",
#'   value_unit = "value_unit",
#'   location = "location",
#'   value = "value"
#' )
#' rec <- read_measure_record_delim(path, cols, source_id = "lc-batch-control")
#' ints <- measure_batch_integrals(
#'   rec,
#'   windows = list(caffeine_control = c(4.8, 5.6)),
#'   result_type = "uncalibrated_integral",
#'   min_prominence = 1.0
#' )
#' ints
#'
#' @export
measure_batch_integrals <- function(
  record,
  windows,
  result_type = c(
    "uncalibrated_integral",
    "istd_relative_integral",
    "channel_area_fraction"
  ),
  manifest = NULL,
  channel_id = NULL,
  istd_window = NULL,
  istd_name = NULL,
  fraction_denominator = c("all_detected_peaks", "declared_windows"),
  peak_algorithm = "prominence",
  min_height = 0,
  min_prominence = 0,
  min_distance = 0,
  algorithm_params = list(),
  integration_method = c("trapezoid", "simpson"),
  baseline = c("local", "none", "global")
) {
  validate_measure_record(record)
  result_type <- rlang::arg_match(result_type)
  fraction_denominator <- rlang::arg_match(fraction_denominator)
  integration_method <- rlang::arg_match(integration_method)
  baseline <- rlang::arg_match(baseline)

  windows <- .validate_integral_windows(
    windows = windows,
    result_type = result_type,
    istd_window = istd_window,
    istd_name = istd_name
  )

  use_istd <- result_type == "istd_relative_integral"
  resolved_istd_name <- if (use_istd) istd_name %||% "istd" else NULL

  if (is.null(channel_id)) {
    if (nrow(record$channels) == 1L) {
      channel_id <- record$channels$channel_id[[1L]]
    } else {
      cli::cli_abort(
        "{.arg channel_id} must be supplied when {.arg record} contains {nrow(record$channels)} channels."
      )
    }
  }

  curves_tbl <- measure_record_curves(record, channel_id = channel_id)
  if (nrow(curves_tbl) == 0L) {
    cli::cli_abort(
      "Channel {.val {channel_id}} contains no curves in {.arg record}."
    )
  }
  if (anyDuplicated(curves_tbl$injection_id)) {
    dup <- curves_tbl$injection_id[duplicated(curves_tbl$injection_id)][[1L]]
    cli::cli_abort(
      "Channel {.val {channel_id}} has multiple curves for injection {.val {dup}}."
    )
  }

  manifest_tbl <- .validate_integral_manifest(manifest, curves_tbl$injection_id)

  curve_match <- match(manifest_tbl$injection_id, curves_tbl$injection_id)
  batch_curves <- curves_tbl[curve_match, , drop = FALSE]
  batch_curves$batch_order <- manifest_tbl$batch_order
  batch_curves$injection_type <- manifest_tbl$injection_type
  batch_curves$dilution_factor <- manifest_tbl$dilution_factor
  .validate_batch_curve_units(batch_curves)

  id_cols <- setdiff(names(batch_curves), ".measures")
  peak_input <- batch_curves[c(id_cols, ".measures")]
  peak_rec <- recipes::recipe(~., data = peak_input) |>
    recipes::update_role(dplyr::all_of(id_cols), new_role = "id") |>
    step_measure_peaks_detect(
      algorithm = peak_algorithm,
      min_height = min_height,
      min_distance = min_distance,
      min_prominence = min_prominence,
      algorithm_params = algorithm_params,
      measures = ".measures"
    ) |>
    step_measure_peaks_integrate(
      method = integration_method,
      baseline = baseline,
      measures = ".measures"
    ) |>
    recipes::prep(training = peak_input)

  baked <- recipes::bake(peak_rec, new_data = NULL)
  n_inj <- nrow(baked)

  all_peaks_list <- vector("list", n_inj)
  total_detected_area <- rep(NA_real_, n_inj)
  for (i in seq_len(n_inj)) {
    pks <- baked$.peaks[[i]]
    if (nrow(pks) > 0L) {
      all_peaks_list[[i]] <- tibble::add_column(
        tibble::as_tibble(pks),
        injection_id = baked$injection_id[[i]],
        sample_id = baked$sample_id[[i]],
        .before = 1L
      )
      pos_areas <- pks$area[is.finite(pks$area) & pks$area > 0]
      if (length(pos_areas) > 0L) {
        total_detected_area[[i]] <- sum(pos_areas)
      }
    } else {
      all_peaks_list[[i]] <- tibble::tibble(
        injection_id = character(),
        sample_id = character(),
        peak_id = integer(),
        location = double(),
        height = double(),
        left_base = double(),
        right_base = double(),
        area = double()
      )
    }
  }

  # Extract window peaks for each declared analyte window
  analyte_names <- names(windows)
  analyte_exts <- lapply(analyte_names, function(nm) {
    .extract_window_peaks(
      baked = baked,
      window = windows[[nm]],
      window_role = "analyte",
      target_name = nm
    )
  })
  names(analyte_exts) <- analyte_names

  # Extract optional ISTD window peaks
  if (use_istd) {
    istd_ext <- .extract_window_peaks(
      baked = baked,
      window = istd_window,
      window_role = "istd",
      target_name = resolved_istd_name
    )
  }

  # Precompute declared-windows denominator when requested
  if (
    result_type == "channel_area_fraction" &&
      fraction_denominator == "declared_windows"
  ) {
    window_denom <- rep(NA_real_, n_inj)
    window_denom_ambiguous <- rep(FALSE, n_inj)
    for (i in seq_len(n_inj)) {
      statuses_i <- vapply(
        analyte_exts,
        function(ext) ext$peak_status[[i]],
        character(1)
      )
      if (any(statuses_i == "interfered")) {
        window_denom_ambiguous[[i]] <- TRUE
      } else {
        areas_i <- vapply(
          analyte_exts,
          function(ext) ext$area[[i]],
          double(1)
        )
        pos_i <- areas_i[is.finite(areas_i) & areas_i > 0]
        if (length(pos_i) > 0L) {
          window_denom[[i]] <- sum(pos_i)
        }
      }
    }
  }

  # Assemble per-(injection_id, analyte) result rows
  value_unit <- switch(
    result_type,
    uncalibrated_integral = "area",
    istd_relative_integral = "area_ratio",
    channel_area_fraction = "area_fraction"
  )

  result_blocks <- vector("list", length(analyte_names))
  for (k in seq_along(analyte_names)) {
    nm <- analyte_names[[k]]
    ext <- analyte_exts[[nm]]
    val <- rep(NA_real_, n_inj)
    outcome <- character(n_inj)

    if (result_type == "uncalibrated_integral") {
      for (i in seq_len(n_inj)) {
        if (ext$peak_status[[i]] == "missing") {
          outcome[[i]] <- "missing_peak"
        } else if (ext$peak_status[[i]] == "interfered") {
          outcome[[i]] <- "interfered_peak"
        } else if (!is.finite(ext$area[[i]])) {
          outcome[[i]] <- "invalid_peak_area"
        } else {
          val[[i]] <- ext$area[[i]]
          outcome[[i]] <- "ok"
        }
      }
    } else if (result_type == "istd_relative_integral") {
      for (i in seq_len(n_inj)) {
        if (istd_ext$peak_status[[i]] == "missing") {
          outcome[[i]] <- "missing_istd"
        } else if (istd_ext$peak_status[[i]] == "interfered") {
          outcome[[i]] <- "interfered_istd"
        } else if (!is.finite(istd_ext$area[[i]]) || istd_ext$area[[i]] <= 0) {
          outcome[[i]] <- "invalid_istd_area"
        } else if (ext$peak_status[[i]] == "missing") {
          outcome[[i]] <- "missing_peak"
        } else if (ext$peak_status[[i]] == "interfered") {
          outcome[[i]] <- "interfered_peak"
        } else if (!is.finite(ext$area[[i]])) {
          outcome[[i]] <- "invalid_peak_area"
        } else {
          val[[i]] <- ext$area[[i]] / istd_ext$area[[i]]
          outcome[[i]] <- "ok"
        }
      }
    } else {
      denom_vec <- if (fraction_denominator == "all_detected_peaks") {
        total_detected_area
      } else {
        window_denom
      }
      ambig_vec <- if (fraction_denominator == "all_detected_peaks") {
        rep(FALSE, n_inj)
      } else {
        window_denom_ambiguous
      }
      for (i in seq_len(n_inj)) {
        if (ext$peak_status[[i]] == "missing") {
          outcome[[i]] <- "missing_peak"
        } else if (ext$peak_status[[i]] == "interfered") {
          outcome[[i]] <- "interfered_peak"
        } else if (ambig_vec[[i]]) {
          outcome[[i]] <- "ambiguous_denominator"
        } else if (!is.finite(ext$area[[i]]) || ext$area[[i]] < 0) {
          outcome[[i]] <- "invalid_peak_area"
        } else if (!is.finite(denom_vec[[i]]) || denom_vec[[i]] <= 0) {
          outcome[[i]] <- "invalid_total_area"
        } else {
          val[[i]] <- ext$area[[i]] / denom_vec[[i]]
          outcome[[i]] <- "ok"
        }
      }
    }

    block <- tibble::tibble(
      batch_order = baked$batch_order,
      sample_id = baked$sample_id,
      injection_id = baked$injection_id,
      curve_id = baked$curve_id,
      channel_id = baked$channel_id,
      injection_type = baked$injection_type,
      analyte = rep(nm, n_inj),
      result_type = rep(result_type, n_inj),
      dilution_factor = baked$dilution_factor,
      peak_count = ext$peak_count,
      peak_status = ext$peak_status,
      peak_location = ext$peak_location,
      peak_height = ext$peak_height,
      left_base = ext$left_base,
      right_base = ext$right_base,
      area = ext$area
    )

    if (use_istd) {
      block <- tibble::add_column(
        block,
        istd_name = rep(resolved_istd_name, n_inj),
        istd_peak_count = istd_ext$peak_count,
        istd_peak_status = istd_ext$peak_status,
        istd_peak_location = istd_ext$peak_location,
        istd_area = istd_ext$area,
        istd_source_row_start = istd_ext$peak_source_row_start,
        istd_source_row_end = istd_ext$peak_source_row_end,
        response_ratio = val
      )
    } else if (result_type == "channel_area_fraction") {
      denom_vec <- if (fraction_denominator == "all_detected_peaks") {
        total_detected_area
      } else {
        window_denom
      }
      block <- tibble::add_column(
        block,
        denominator_area = denom_vec,
        area_fraction = val,
        area_pct = 100 * val,
        fraction_denominator = rep(fraction_denominator, n_inj)
      )
    }

    block <- tibble::add_column(
      block,
      value = val,
      value_unit = rep(value_unit, n_inj),
      outcome = outcome,
      source_id = baked$source_id,
      source_name = baked$source_name,
      source_sha256 = baked$source_sha256,
      source_row_start = baked$source_row_start,
      source_row_end = baked$source_row_end,
      peak_source_row_start = ext$peak_source_row_start,
      peak_source_row_end = ext$peak_source_row_end
    )

    result_blocks[[k]] <- block
  }

  results_tbl <- purrr::list_rbind(result_blocks)
  if (nrow(results_tbl) > 0L) {
    ord_res <- order(
      results_tbl$batch_order,
      match(results_tbl$analyte, analyte_names)
    )
    results_tbl <- results_tbl[ord_res, , drop = FALSE]
  }

  cand_blocks <- lapply(analyte_exts, `[[`, "candidates")
  if (use_istd) {
    cand_blocks <- c(cand_blocks, list(istd_ext$candidates))
  }
  candidates_tbl <- purrr::list_rbind(cand_blocks)
  if (nrow(candidates_tbl) > 0L) {
    ord_c <- order(
      candidates_tbl$batch_order,
      candidates_tbl$window_role,
      candidates_tbl$location
    )
    candidates_tbl <- candidates_tbl[ord_c, , drop = FALSE]
  }

  method_info <- list(
    result_type = result_type,
    channel_id = channel_id,
    windows = lapply(windows, as.numeric),
    istd_name = resolved_istd_name,
    istd_window = if (use_istd) as.numeric(istd_window) else NULL,
    fraction_denominator = if (result_type == "channel_area_fraction") {
      fraction_denominator
    } else {
      NULL
    },
    axis_unit = unique(baked$axis_unit[!is.na(baked$axis_unit)]),
    value_unit = unique(baked$value_unit[!is.na(baked$value_unit)]),
    peak_algorithm = peak_algorithm,
    min_height = min_height,
    min_prominence = min_prominence,
    min_distance = min_distance,
    integration_method = integration_method,
    baseline = baseline,
    source_sha256 = unique(baked$source_sha256[!is.na(baked$source_sha256)])
  )

  structure(
    list(
      results = results_tbl,
      candidates = candidates_tbl,
      peaks = purrr::list_rbind(all_peaks_list),
      method = method_info
    ),
    class = c("measure_batch_integrals", "list")
  )
}

#' Test whether an object is a batch integrals result
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_batch_integrals`; otherwise
#'   `FALSE`.
#'
#' @export
is_measure_batch_integrals <- function(x) {
  inherits(x, "measure_batch_integrals")
}

#' @rdname measure_batch_integrals
#' @param x A `measure_batch_integrals` object.
#' @param ... Additional arguments (unused).
#' @export
print.measure_batch_integrals <- function(x, ...) {
  m <- x$method
  res <- x$results
  n_inj <- length(unique(res$injection_id))
  cat("<measure_batch_integrals>\n")
  cat(
    "  Result type: ",
    m$result_type,
    " (channel: ",
    m$channel_id,
    ")\n",
    sep = ""
  )
  cat("  Analytes: ", paste(names(m$windows), collapse = ", "), "\n", sep = "")
  if (!is.null(m$istd_window)) {
    cat(
      "  Internal standard: ",
      m$istd_name,
      " [",
      format(m$istd_window[1], digits = 5),
      ", ",
      format(m$istd_window[2], digits = 5),
      "]\n",
      sep = ""
    )
  }
  if (!is.null(m$fraction_denominator)) {
    cat("  Denominator: ", m$fraction_denominator, "\n", sep = "")
  }
  cat("  Injections: ", n_inj, " (", nrow(res), " analyte rows)\n", sep = "")
  outcome_counts <- table(res$outcome)
  outcome_summary <- paste(
    paste0(names(outcome_counts), "=", as.integer(outcome_counts)),
    collapse = ", "
  )
  cat("  Outcomes: ", outcome_summary, "\n", sep = "")
  invisible(x)
}

#' @rdname measure_batch_integrals
#' @param object A `measure_batch_integrals` object.
#' @export
summary.measure_batch_integrals <- function(object, ...) {
  object$results
}

#' @rdname measure_batch_integrals
#' @param type Which table to return: `"results"` (default), `"candidates"`,
#'   or `"peaks"`.
#' @importFrom generics tidy
#' @export
tidy.measure_batch_integrals <- function(
  x,
  type = c("results", "candidates", "peaks"),
  ...
) {
  type <- rlang::arg_match(type)
  x[[type]]
}

# ==============================================================================
# Stoichiometric Reaction Conversion, Selectivity, and Analytical Yield
# ==============================================================================

#' Compute reaction conversion, selectivity, and analytical yield
#'
#' `measure_reaction_metrics()` calculates molar/concentration-basis reaction
#' conversion, selectivity, and analytical yield from quantified batch results
#' only when declared starting amounts, stoichiometry, and valid calibration
#' or response factors are supplied.
#'
#' Uncalibrated peak areas and detector-channel area percentages are NOT molar
#' fractions, concentrations, or chemical purity:
#' - Passing a `measure_batch_integrals` object with
#'   `result_type = "channel_area_fraction"` is always rejected.
#' - Passing a `measure_batch_integrals` object with
#'   `result_type = "uncalibrated_integral"` or `"istd_relative_integral"`
#'   requires explicit positive `response_factors` (signal or ratio per
#'   concentration unit) for every analyte used in the calculation.
#' - Passing a [measure_quantify_batch()] result (or a named list of
#'   `measure_batch_results` objects, one per analyte) uses the calibrated
#'   `reported_conc` values directly.
#'
#' Missing peaks, interfered peaks, failed internal standards, and out-of-range
#' concentrations remain `NA` with explicit status columns rather than being
#' replaced by zero (which would falsely report 100% conversion or 0% yield).
#' Out-of-bounds physical values (e.g., yield > 100% or negative conversion)
#' are preserved unclipped and annotated in `flags`.
#'
#' @param batch One of:
#'   - A `measure_batch_results` object from [measure_quantify_batch()] (for
#'     single-analyte analytical yield with `substrate = NULL`).
#'   - A named list of `measure_batch_results` objects (one per analyte, e.g.,
#'     `list(substrate = batch_sub, product = batch_prod)`).
#'   - A `measure_batch_integrals` object from [measure_batch_integrals()] with
#'     `result_type` in `c("uncalibrated_integral", "istd_relative_integral")`
#'     paired with explicit `response_factors`.
#' @param product Single non-empty string naming the product analyte.
#' @param starting_conc Positive finite starting concentration/amount of the
#'   limiting reagent: either a scalar (constant across all injections), a
#'   named numeric vector keyed by `injection_id`, or a data frame with columns
#'   `injection_id` and `starting_conc`.
#' @param substrate Optional single non-empty string naming the limiting
#'   reagent analyte used to calculate conversion and selectivity. Set to
#'   `NULL` to calculate analytical yield only.
#' @param stoichiometry Positive finite stoichiometric molar ratio
#'   `nu_product / nu_limiting` (default `1`, meaning 1 mol limiting reagent
#'   theoretically forms 1 mol product). Theoretical product concentration is
#'   `starting_conc * stoichiometry`.
#' @param response_factors Named positive finite numeric vector of response
#'   factors (`signal_or_ratio / in_vial_conc`) required when `batch` is a
#'   `measure_batch_integrals` object; disallowed for calibrated
#'   `measure_batch_results` inputs.
#' @param conc_unit Optional single non-empty string declaring concentration
#'   units. Inferred from `measure_batch_results` when available; supplying a
#'   different unit than the calibrated batch errors rather than relabeling
#'   without conversion.
#' @param molecular_weights Optional named positive finite numeric vector of
#'   molecular weights (in g/mol) required to convert mass-basis concentrations
#'   (e.g., `"mg/L"`, `"g/L"`, `"ug/mL"`, `"ppm"`) to a molar basis before
#'   applying `stoichiometry`. Must name `product` and either `substrate` (when
#'   supplied) or `"limiting"` (when `substrate = NULL`). Disallowed when
#'   concentrations are already declared on a molar basis.
#'
#' @return A `measure_reaction_metrics` object with components:
#'   - `results`: Per-injection tibble with `batch_order`, `sample_id`,
#'     `injection_id`, `starting_conc`, `stoichiometry`, `conc_unit`,
#'     `substrate_conc`, `substrate_outcome`, `product_conc`, `product_outcome`,
#'     `conversion_pct`, `yield_pct`, `selectivity_pct`, `status`, `flags`,
#'     `basis_result_type`, and `source_sha256`.
#'   - `method`: Named list of declared stoichiometry, analytes, response
#'     factors, molecular weights, molar conversion basis, calibration
#'     revisions, and units.
#'
#' @seealso [measure_quantify_batch()], [measure_batch_integrals()]
#'
#' @examples
#' times <- seq(3, 8.5, by = 0.05)
#' make_rxn <- function(sub_a, prod_a, istd_a) {
#'   g <- function(a, rt) {
#'     if (a > 0) (a / (0.12 * sqrt(2 * pi))) * exp(-0.5 * ((times - rt) / 0.12)^2) else 0
#'   }
#'   new_measure_tbl(times, 0.2 + g(sub_a, 4.5) + g(prod_a, 6.0) + g(istd_a, 7.5))
#' }
#' rec <- measure_record(
#'   samples = tibble::tibble(sample_id = c("RXN-1", "RXN-2")),
#'   injections = tibble::tibble(
#'     injection_id = c("INJ-1", "INJ-2"),
#'     sample_id = c("RXN-1", "RXN-2")
#'   ),
#'   channels = tibble::tibble(channel_id = "uv", channel_name = "UV"),
#'   curves = tibble::tibble(
#'     curve_id = c("C-1", "C-2"),
#'     injection_id = c("INJ-1", "INJ-2"),
#'     channel_id = c("uv", "uv"),
#'     .measures = list(
#'       make_rxn(20, 60, 40),
#'       make_rxn(5, 72, 40)
#'     )
#'   )
#' )
#' ints <- measure_batch_integrals(
#'   rec,
#'   windows = list(ester = c(4.1, 4.9), acid = c(5.6, 6.4)),
#'   result_type = "istd_relative_integral",
#'   istd_window = c(7.1, 7.9),
#'   min_prominence = 1.0
#' )
#' measure_reaction_metrics(
#'   ints,
#'   product = "acid",
#'   substrate = "ester",
#'   starting_conc = 100,
#'   response_factors = c(ester = 0.02, acid = 0.02),
#'   conc_unit = "mM"
#' )
#'
#' @export
measure_reaction_metrics <- function(
  batch,
  product,
  starting_conc,
  substrate = NULL,
  stoichiometry = 1,
  response_factors = NULL,
  conc_unit = NULL,
  molecular_weights = NULL
) {
  rlang::check_string(product, allow_empty = FALSE)
  if (!nzchar(trimws(product))) {
    cli::cli_abort(
      "{.arg product} must be a single non-empty character string."
    )
  }
  rlang::check_string(substrate, allow_empty = FALSE, allow_null = TRUE)
  if (!is.null(substrate) && !nzchar(trimws(substrate))) {
    cli::cli_abort(
      "{.arg substrate} must be a single non-empty character string or NULL."
    )
  }
  if (!is.null(substrate) && identical(substrate, product)) {
    cli::cli_abort(
      "{.arg substrate} and {.arg product} must be distinct analytes."
    )
  }

  rlang::check_number_decimal(stoichiometry, allow_infinite = FALSE)
  if (stoichiometry <= 0) {
    cli::cli_abort("{.arg stoichiometry} must be a positive finite number.")
  }

  rlang::check_string(conc_unit, allow_empty = FALSE, allow_null = TRUE)
  if (!is.null(conc_unit) && !nzchar(trimws(conc_unit))) {
    cli::cli_abort(
      "{.arg conc_unit} must be a single non-empty character string or NULL."
    )
  }

  required_analytes <- c(product, substrate)
  extracted <- .extract_reaction_concentrations(
    batch = batch,
    required_analytes = required_analytes,
    response_factors = response_factors,
    conc_unit = conc_unit
  )

  inj_tbl <- extracted$injections
  conc_map <- extracted$analytes
  resolved_unit <- extracted$conc_unit
  basis_type <- extracted$basis_result_type
  cal_revisions <- extracted$calibration_revisions

  molar_basis <- .resolve_reaction_molar_basis(
    resolved_unit = resolved_unit,
    molecular_weights = molecular_weights,
    product = product,
    substrate = substrate
  )

  n_inj <- nrow(inj_tbl)
  start_vec <- .resolve_starting_conc(starting_conc, inj_tbl$injection_id)

  prod_df <- conc_map[[product]]
  prod_idx <- match(inj_tbl$injection_id, prod_df$injection_id)
  prod_conc <- prod_df$conc[prod_idx]
  prod_outcome <- prod_df$outcome[prod_idx]
  prod_valid <- prod_df$valid[prod_idx]

  if (!is.null(substrate)) {
    sub_df <- conc_map[[substrate]]
    sub_idx <- match(inj_tbl$injection_id, sub_df$injection_id)
    sub_conc <- sub_df$conc[sub_idx]
    sub_outcome <- sub_df$outcome[sub_idx]
    sub_valid <- sub_df$valid[sub_idx]
  } else {
    sub_conc <- rep(NA_real_, n_inj)
    sub_outcome <- rep(NA_character_, n_inj)
    sub_valid <- rep(FALSE, n_inj)
  }

  conversion_pct <- rep(NA_real_, n_inj)
  yield_pct <- rep(NA_real_, n_inj)
  selectivity_pct <- rep(NA_real_, n_inj)
  status <- character(n_inj)
  flags <- rep(NA_character_, n_inj)

  mw_lim <- molar_basis$mw_limiting
  mw_prod <- molar_basis$mw_product
  mw_sub <- molar_basis$mw_substrate

  for (i in seq_len(n_inj)) {
    c0 <- start_vec[[i]]
    n0 <- c0 / mw_lim
    theo_n_prod <- n0 * stoichiometry
    row_flags <- character()

    p_ok <- isTRUE(prod_valid[[i]]) && is.finite(prod_conc[[i]])
    s_ok <- !is.null(substrate) &&
      isTRUE(sub_valid[[i]]) &&
      is.finite(sub_conc[[i]])

    n_prod <- if (p_ok) prod_conc[[i]] / mw_prod else NA_real_
    n_sub <- if (s_ok) sub_conc[[i]] / mw_sub else NA_real_

    if (p_ok) {
      yield_pct[[i]] <- 100 * n_prod / theo_n_prod
      if (yield_pct[[i]] > 100) {
        row_flags <- c(row_flags, "exceeds_theoretical_yield")
      }
      if (yield_pct[[i]] < 0) {
        row_flags <- c(row_flags, "negative_yield")
      }
    }

    if (!is.null(substrate) && s_ok) {
      consumed_n <- n0 - n_sub
      conversion_pct[[i]] <- 100 * consumed_n / n0
      if (conversion_pct[[i]] < 0) {
        row_flags <- c(row_flags, "negative_conversion")
      }
      if (conversion_pct[[i]] > 100) {
        row_flags <- c(row_flags, "exceeds_100pct_conversion")
      }
      if (p_ok) {
        if (consumed_n > 0) {
          selectivity_pct[[i]] <- 100 *
            (n_prod / stoichiometry) /
            consumed_n
          if (selectivity_pct[[i]] > 100) {
            row_flags <- c(row_flags, "selectivity_exceeds_100")
          }
          if (selectivity_pct[[i]] < 0) {
            row_flags <- c(row_flags, "negative_selectivity")
          }
        } else {
          row_flags <- c(row_flags, "non_positive_conversion")
        }
      }
    }

    if (is.null(substrate)) {
      status[[i]] <- if (p_ok) "ok" else paste0("product_", prod_outcome[[i]])
    } else if (p_ok && s_ok) {
      status[[i]] <- if ((n0 - n_sub) > 0) {
        "ok"
      } else {
        "non_positive_conversion"
      }
    } else if (!p_ok && !s_ok) {
      status[[i]] <- "substrate_and_product_unquantified"
    } else if (!p_ok) {
      status[[i]] <- paste0("product_", prod_outcome[[i]])
    } else {
      status[[i]] <- paste0("substrate_", sub_outcome[[i]])
    }

    if (length(row_flags) > 0L) {
      flags[[i]] <- paste(row_flags, collapse = ";")
    }
  }

  results_tbl <- tibble::tibble(
    batch_order = inj_tbl$batch_order,
    sample_id = inj_tbl$sample_id,
    injection_id = inj_tbl$injection_id,
    starting_conc = start_vec,
    stoichiometry = rep(as.numeric(stoichiometry), n_inj),
    conc_unit = rep(resolved_unit %||% NA_character_, n_inj),
    substrate = rep(substrate %||% NA_character_, n_inj),
    substrate_conc = sub_conc,
    substrate_outcome = sub_outcome,
    product = rep(product, n_inj),
    product_conc = prod_conc,
    product_outcome = prod_outcome,
    conversion_pct = conversion_pct,
    yield_pct = yield_pct,
    selectivity_pct = selectivity_pct,
    status = status,
    flags = flags,
    basis_result_type = rep(basis_type, n_inj),
    source_sha256 = inj_tbl$source_sha256
  )

  method_info <- list(
    product = product,
    substrate = substrate,
    stoichiometry = as.numeric(stoichiometry),
    conc_unit = resolved_unit,
    molar_basis = molar_basis$basis,
    molecular_weights = molecular_weights,
    basis_result_type = basis_type,
    response_factors = response_factors,
    calibration_revisions = cal_revisions
  )

  structure(
    list(
      results = results_tbl,
      method = method_info
    ),
    class = c("measure_reaction_metrics", "list")
  )
}

#' Test whether an object is a reaction metrics result
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_reaction_metrics`; otherwise
#'   `FALSE`.
#'
#' @export
is_measure_reaction_metrics <- function(x) {
  inherits(x, "measure_reaction_metrics")
}

#' @rdname measure_reaction_metrics
#' @param x A `measure_reaction_metrics` object.
#' @param ... Additional arguments (unused).
#' @export
print.measure_reaction_metrics <- function(x, ...) {
  m <- x$method
  res <- x$results
  cat("<measure_reaction_metrics>\n")
  cat(
    "  Product: ",
    m$product,
    if (!is.null(m$substrate)) {
      paste0(" (substrate: ", m$substrate, ")")
    } else {
      ""
    },
    "\n",
    sep = ""
  )
  cat(
    "  Stoichiometry: ",
    format(m$stoichiometry, digits = 5),
    " | Basis: ",
    m$basis_result_type,
    "\n",
    sep = ""
  )
  cat(
    "  Injections: ",
    nrow(res),
    " (ok = ",
    sum(res$status == "ok"),
    ", flagged = ",
    sum(!is.na(res$flags)),
    ")\n",
    sep = ""
  )
  invisible(x)
}

#' @rdname measure_reaction_metrics
#' @param object A `measure_reaction_metrics` object.
#' @export
summary.measure_reaction_metrics <- function(object, ...) {
  object$results
}

#' @rdname measure_reaction_metrics
#' @importFrom generics tidy
#' @export
tidy.measure_reaction_metrics <- function(x, ...) {
  x$results
}

# ==============================================================================
# Internal validation & extraction helpers
# ==============================================================================

.validate_integral_windows <- function(
  windows,
  result_type,
  istd_window,
  istd_name,
  call = rlang::caller_env()
) {
  if (!is.list(windows) || length(windows) == 0L) {
    cli::cli_abort(
      "{.arg windows} must be a non-empty named list of length-2 numeric vectors.",
      call = call
    )
  }
  nms <- names(windows)
  if (
    is.null(nms) ||
      anyNA(nms) ||
      !all(nzchar(trimws(nms))) ||
      anyDuplicated(nms)
  ) {
    cli::cli_abort(
      "{.arg windows} must have unique, non-empty names.",
      call = call
    )
  }

  for (nm in nms) {
    w <- windows[[nm]]
    if (
      !is.numeric(w) ||
        length(w) != 2L ||
        !all(is.finite(w)) ||
        w[[1L]] >= w[[2L]]
    ) {
      cli::cli_abort(
        "Window {.val {nm}} must be a length-2 finite numeric vector with {.code min < max}.",
        call = call
      )
    }
  }

  if (length(nms) > 1L) {
    for (a in seq_len(length(nms) - 1L)) {
      wa <- windows[[a]]
      for (b in seq.int(a + 1L, length(nms))) {
        wb <- windows[[b]]
        if (!(wa[[2L]] < wb[[1L]] || wb[[2L]] < wa[[1L]])) {
          cli::cli_abort(
            "Analyte windows {.val {nms[[a]]}} and {.val {nms[[b]]}} must not overlap.",
            call = call
          )
        }
      }
    }
  }

  if (result_type == "istd_relative_integral") {
    if (
      is.null(istd_window) ||
        !is.numeric(istd_window) ||
        length(istd_window) != 2L ||
        !all(is.finite(istd_window)) ||
        istd_window[[1L]] >= istd_window[[2L]]
    ) {
      cli::cli_abort(
        "{.arg istd_window} must be a length-2 finite numeric vector with {.code istd_window[1] < istd_window[2]} when {.code result_type = \"istd_relative_integral\"}.",
        call = call
      )
    }
    for (nm in nms) {
      w <- windows[[nm]]
      if (!(w[[2L]] < istd_window[[1L]] || istd_window[[2L]] < w[[1L]])) {
        cli::cli_abort(
          "{.arg istd_window} must not overlap analyte window {.val {nm}}.",
          call = call
        )
      }
    }
    rlang::check_string(
      istd_name,
      allow_empty = FALSE,
      allow_null = TRUE,
      call = call
    )
    if (!is.null(istd_name) && !nzchar(trimws(istd_name))) {
      cli::cli_abort(
        "{.arg istd_name} must be a single non-empty character string or NULL.",
        call = call
      )
    }
  } else {
    if (!is.null(istd_window)) {
      cli::cli_abort(
        "{.arg istd_window} is only supported when {.code result_type = \"istd_relative_integral\"}.",
        call = call
      )
    }
    if (!is.null(istd_name)) {
      cli::cli_abort(
        "{.arg istd_name} is only supported when {.code result_type = \"istd_relative_integral\"}.",
        call = call
      )
    }
  }

  windows
}

.validate_integral_manifest <- function(
  manifest,
  available_injections,
  call = rlang::caller_env()
) {
  if (is.null(manifest)) {
    return(tibble::tibble(
      batch_order = seq_along(available_injections),
      injection_id = available_injections,
      injection_type = rep(NA_character_, length(available_injections)),
      dilution_factor = rep(1, length(available_injections))
    ))
  }

  rlang::check_data_frame(manifest, call = call)
  if (!"injection_id" %in% names(manifest)) {
    cli::cli_abort(
      "{.arg manifest} must contain an {.field injection_id} column.",
      call = call
    )
  }
  if (nrow(manifest) == 0L) {
    cli::cli_abort(
      "{.arg manifest} must contain at least one injection.",
      call = call
    )
  }

  inj_id <- manifest$injection_id
  if (!is.character(inj_id) || anyNA(inj_id) || !all(nzchar(trimws(inj_id)))) {
    cli::cli_abort(
      "{.field manifest$injection_id} must be non-missing, non-empty character strings.",
      call = call
    )
  }
  if (anyDuplicated(inj_id)) {
    dup <- inj_id[duplicated(inj_id)][[1L]]
    cli::cli_abort(
      "{.field manifest$injection_id} contains duplicate ID {.val {dup}}.",
      call = call
    )
  }
  unknown_inj <- setdiff(inj_id, available_injections)
  if (length(unknown_inj) > 0L) {
    cli::cli_abort(
      "Manifest injection{?s} not found in the selected record channel: {.val {unknown_inj}}.",
      call = call
    )
  }

  if ("batch_order" %in% names(manifest)) {
    ord <- manifest$batch_order
    if (!is.numeric(ord) || !all(is.finite(ord)) || any(ord != floor(ord))) {
      cli::cli_abort(
        "{.field manifest$batch_order} must contain finite whole numbers.",
        call = call
      )
    }
    ord <- as.integer(ord)
  } else {
    ord <- seq_len(nrow(manifest))
  }

  if ("dilution_factor" %in% names(manifest)) {
    dil <- manifest$dilution_factor
    if (!is.numeric(dil) || !all(is.finite(dil)) || any(dil <= 0)) {
      cli::cli_abort(
        "{.field manifest$dilution_factor} must contain finite positive numbers.",
        call = call
      )
    }
    dil <- as.numeric(dil)
  } else {
    dil <- rep(1, nrow(manifest))
  }

  if ("injection_type" %in% names(manifest)) {
    inj_type <- as.character(manifest$injection_type)
  } else {
    inj_type <- rep(NA_character_, nrow(manifest))
  }

  tibble::tibble(
    batch_order = ord,
    injection_id = inj_id,
    injection_type = inj_type,
    dilution_factor = dil
  )
}

.extract_reaction_concentrations <- function(
  batch,
  required_analytes,
  response_factors,
  conc_unit,
  call = rlang::caller_env()
) {
  if (is_measure_batch_integrals(batch)) {
    rt <- batch$method$result_type
    if (identical(rt, "channel_area_fraction")) {
      cli::cli_abort(
        c(
          "Cannot compute reaction conversion, selectivity, or analytical yield from {.val channel_area_fraction} results.",
          "i" = "Detector area fractions are not molar fractions, concentrations, or chemical purity.",
          "i" = "Use calibrated {.fn measure_quantify_batch} results or supply declared {.arg response_factors} with {.val uncalibrated_integral} or {.val istd_relative_integral} results."
        ),
        call = call
      )
    }
    if (is.null(response_factors)) {
      cli::cli_abort(
        c(
          "{.arg response_factors} must be explicitly supplied when computing reaction metrics from {.cls measure_batch_integrals} ({.val {rt}}).",
          "i" = "Uncalibrated peak areas or area ratios cannot be treated as molar concentrations without declared response factors."
        ),
        call = call
      )
    }
    if (
      !is.numeric(response_factors) ||
        is.null(names(response_factors)) ||
        anyNA(names(response_factors)) ||
        !all(is.finite(response_factors)) ||
        any(response_factors <= 0)
    ) {
      cli::cli_abort(
        "{.arg response_factors} must be a named vector of positive finite numbers.",
        call = call
      )
    }
    missing_rf <- setdiff(required_analytes, names(response_factors))
    if (length(missing_rf) > 0L) {
      cli::cli_abort(
        "{.arg response_factors} is missing required analyte{?s}: {.val {missing_rf}}.",
        call = call
      )
    }

    res <- batch$results
    avail <- unique(res$analyte)
    missing_a <- setdiff(required_analytes, avail)
    if (length(missing_a) > 0L) {
      cli::cli_abort(
        "Required analyte{?s} not found in {.arg batch}: {.val {missing_a}}.",
        call = call
      )
    }

    inj_dedup <- res[!duplicated(res$injection_id), , drop = FALSE]
    injections <- inj_dedup[c(
      "batch_order",
      "sample_id",
      "injection_id",
      "source_sha256"
    )]

    analytes <- lapply(required_analytes, function(nm) {
      sub <- res[res$analyte == nm, , drop = FALSE]
      rf <- response_factors[[nm]]
      valid <- sub$outcome == "ok" & is.finite(sub$value)
      conc <- ifelse(valid, (sub$value / rf) * sub$dilution_factor, NA_real_)
      tibble::tibble(
        injection_id = sub$injection_id,
        conc = conc,
        outcome = sub$outcome,
        valid = valid
      )
    })
    names(analytes) <- required_analytes

    return(list(
      injections = injections,
      analytes = analytes,
      conc_unit = conc_unit,
      basis_result_type = paste0(rt, "_with_response_factors"),
      calibration_revisions = NULL
    ))
  }

  # Calibrated measure_batch_results (single object or named list)
  if (!is.null(response_factors)) {
    cli::cli_abort(
      "{.arg response_factors} cannot be supplied with calibrated {.cls measure_batch_results} inputs.",
      call = call
    )
  }

  if (is_measure_batch_results(batch)) {
    batch_list <- stats::setNames(list(batch), batch$method$analyte)
  } else if (
    is.list(batch) &&
      length(batch) > 0L &&
      all(vapply(batch, is_measure_batch_results, logical(1)))
  ) {
    batch_list <- batch
    if (is.null(names(batch_list)) || !all(nzchar(names(batch_list)))) {
      names(batch_list) <- vapply(
        batch_list,
        function(b) b$method$analyte,
        character(1)
      )
    }
  } else {
    cli::cli_abort(
      "{.arg batch} must be a {.cls measure_batch_results}, a list of {.cls measure_batch_results}, or a {.cls measure_batch_integrals} object.",
      call = call
    )
  }

  missing_a <- setdiff(required_analytes, names(batch_list))
  if (length(missing_a) > 0L) {
    cli::cli_abort(
      "Required analyte{?s} not found in {.arg batch}: {.val {missing_a}}.",
      call = call
    )
  }

  selected <- batch_list[required_analytes]
  units <- unique(vapply(
    selected,
    function(b) b$method$conc_unit %||% NA_character_,
    character(1)
  ))
  units <- units[!is.na(units)]
  if (length(units) > 1L) {
    cli::cli_abort(
      "Calibrated batch objects have incompatible concentration units: {.val {units}}.",
      call = call
    )
  }
  if (
    length(units) == 1L &&
      !is.null(conc_unit) &&
      !identical(conc_unit, units[[1L]])
  ) {
    cli::cli_abort(
      "Declared {.arg conc_unit} ({.val {conc_unit}}) conflicts with calibrated batch unit ({.val {units[[1L]]}}).",
      call = call
    )
  }
  resolved_unit <- if (length(units) == 1L) units[[1L]] else conc_unit

  first_res <- selected[[1L]]$results
  common_ids <- first_res$injection_id
  for (b in selected[-1L]) {
    common_ids <- intersect(common_ids, b$results$injection_id)
  }
  if (length(common_ids) == 0L) {
    cli::cli_abort(
      "No shared {.field injection_id} values found across the supplied batch objects.",
      call = call
    )
  }
  base_rows <- first_res[
    match(common_ids, first_res$injection_id),
    ,
    drop = FALSE
  ]
  injections <- base_rows[c(
    "batch_order",
    "sample_id",
    "injection_id",
    "source_sha256"
  )]

  analytes <- lapply(required_analytes, function(nm) {
    r <- selected[[nm]]$results
    r <- r[match(common_ids, r$injection_id), , drop = FALSE]
    valid <- r$outcome %in%
      c("ok", "calibrated", "qc_pass") &
      is.finite(r$reported_conc)
    tibble::tibble(
      injection_id = r$injection_id,
      conc = ifelse(valid, r$reported_conc, NA_real_),
      outcome = r$outcome,
      valid = valid
    )
  })
  names(analytes) <- required_analytes

  result_types <- unique(vapply(
    selected,
    function(b) b$method$result_type,
    character(1)
  ))
  cal_revs <- stats::setNames(
    vapply(selected, function(b) b$method$calibration_revision, character(1)),
    required_analytes
  )

  list(
    injections = injections,
    analytes = analytes,
    conc_unit = resolved_unit,
    basis_result_type = paste(result_types, collapse = "+"),
    calibration_revisions = cal_revs
  )
}

.resolve_starting_conc <- function(
  starting_conc,
  injection_ids,
  call = rlang::caller_env()
) {
  if (is.data.frame(starting_conc)) {
    if (!all(c("injection_id", "starting_conc") %in% names(starting_conc))) {
      cli::cli_abort(
        "Data frame {.arg starting_conc} must have columns {.field injection_id} and {.field starting_conc}.",
        call = call
      )
    }
    if (!is.numeric(starting_conc$starting_conc)) {
      cli::cli_abort(
        "{.field starting_conc$starting_conc} must be numeric.",
        call = call
      )
    }
    idx <- match(injection_ids, starting_conc$injection_id)
    if (anyNA(idx)) {
      missing_ids <- injection_ids[is.na(idx)]
      cli::cli_abort(
        "{.arg starting_conc} is missing injection{?s}: {.val {missing_ids}}.",
        call = call
      )
    }
    vals <- as.numeric(starting_conc$starting_conc[idx])
  } else if (is.numeric(starting_conc) && length(starting_conc) == 1L) {
    vals <- rep(as.numeric(starting_conc), length(injection_ids))
  } else if (is.numeric(starting_conc) && !is.null(names(starting_conc))) {
    idx <- match(injection_ids, names(starting_conc))
    if (anyNA(idx)) {
      missing_ids <- injection_ids[is.na(idx)]
      cli::cli_abort(
        "{.arg starting_conc} is missing injection{?s}: {.val {missing_ids}}.",
        call = call
      )
    }
    vals <- as.numeric(starting_conc[idx])
  } else {
    cli::cli_abort(
      "{.arg starting_conc} must be a positive finite scalar, a named numeric vector keyed by {.field injection_id}, or a data frame with {.field injection_id} and {.field starting_conc}.",
      call = call
    )
  }

  if (!all(is.finite(vals)) || any(vals <= 0)) {
    cli::cli_abort(
      "{.arg starting_conc} values must all be finite and strictly positive.",
      call = call
    )
  }
  vals
}

.resolve_reaction_molar_basis <- function(
  resolved_unit,
  molecular_weights,
  product,
  substrate,
  call = rlang::caller_env()
) {
  # Canonicalize micro symbols and volume/mol case so spellings like "mmol/l"
  # and "µmol/L" match consistently while preserving M (molar) vs m (mass).
  normalize_unit <- function(u) {
    u <- trimws(u)
    u <- gsub("\u00b5|\u03bc", "u", u)
    u
  }
  molar_units_exact <- c("M", "mM", "uM", "nM", "pM", "fM")
  molar_units_ci <- c(
    "mol/l",
    "mmol/l",
    "umol/l",
    "nmol/l",
    "pmol/l",
    "mol/ml",
    "mmol/ml",
    "umol/ml",
    "mol",
    "mmol",
    "umol",
    "nmol",
    "pmol"
  )
  mass_units <- c(
    "g/l",
    "mg/l",
    "ug/l",
    "ng/l",
    "pg/l",
    "g/ml",
    "mg/ml",
    "ug/ml",
    "ng/ml",
    "pg/ml",
    "ppm",
    "ppb",
    "mg/kg",
    "ug/kg",
    "g/kg",
    "g",
    "mg",
    "ug",
    "ng",
    "wt%",
    "%w/v",
    "%w/w"
  )

  unit_trimmed <- if (!is.null(resolved_unit)) {
    normalize_unit(resolved_unit)
  } else {
    NULL
  }
  is_molar <- !is.null(unit_trimmed) &&
    ((unit_trimmed %in% molar_units_exact) ||
      (tolower(unit_trimmed) %in% molar_units_ci))
  is_mass <- !is.null(unit_trimmed) && (tolower(unit_trimmed) %in% mass_units)

  if (!is.null(molecular_weights)) {
    if (is_molar) {
      cli::cli_abort(
        "{.arg molecular_weights} should only be supplied for mass-basis concentrations, not molar unit {.val {resolved_unit}}.",
        call = call
      )
    }
    if (
      !is.numeric(molecular_weights) ||
        is.null(names(molecular_weights)) ||
        anyNA(names(molecular_weights)) ||
        !all(is.finite(molecular_weights)) ||
        any(molecular_weights <= 0)
    ) {
      cli::cli_abort(
        "{.arg molecular_weights} must be a named vector of positive finite numbers (g/mol).",
        call = call
      )
    }
    if (!(product %in% names(molecular_weights))) {
      cli::cli_abort(
        "{.arg molecular_weights} must include product {.val {product}}.",
        call = call
      )
    }
    mw_prod <- as.numeric(molecular_weights[[product]])

    if (!is.null(substrate)) {
      if (!(substrate %in% names(molecular_weights))) {
        cli::cli_abort(
          "{.arg molecular_weights} must include substrate {.val {substrate}}.",
          call = call
        )
      }
      mw_lim <- as.numeric(molecular_weights[[substrate]])
      mw_sub <- mw_lim
    } else {
      lim_candidates <- intersect(
        c("limiting", "limiting_reagent"),
        names(molecular_weights)
      )
      if (length(lim_candidates) == 0L) {
        cli::cli_abort(
          "{.arg molecular_weights} must include {.val limiting} (the limiting reagent's molecular weight) when {.code substrate = NULL}.",
          call = call
        )
      }
      mw_lim <- as.numeric(molecular_weights[[lim_candidates[[1L]]]])
      mw_sub <- NA_real_
    }

    return(list(
      basis = "mass_converted_to_molar",
      mw_limiting = mw_lim,
      mw_product = mw_prod,
      mw_substrate = mw_sub
    ))
  }

  if (is_mass) {
    cli::cli_abort(
      c(
        "Cannot apply molar {.arg stoichiometry} directly to mass concentration unit {.val {resolved_unit}}.",
        "i" = "Provide concentrations on a molar basis (e.g., {.val mM}, {.val mol/L}) or supply named {.arg molecular_weights} (in g/mol) to convert mass concentrations to a molar basis."
      ),
      call = call
    )
  }

  if (is.null(unit_trimmed) || !is_molar) {
    cli::cli_abort(
      c(
        "Stoichiometric reaction metrics require either a declared molar {.arg conc_unit} (e.g., {.val mM}, {.val mol/L}) or explicit {.arg molecular_weights} (in g/mol).",
        "x" = "Got {.field conc_unit} = {.val {resolved_unit %||% '<undeclared>'}}."
      ),
      call = call
    )
  }

  list(
    basis = "molar",
    mw_limiting = 1,
    mw_product = 1,
    mw_substrate = 1
  )
}
