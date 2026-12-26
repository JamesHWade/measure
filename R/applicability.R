# ==============================================================================
# Step & Pack Applicability Metadata and Evaluation (#233)
#
# Lets analysts, technique packs, and automated agents ask which registered
# steps and packs apply to a given dataset, recipe, record, or nD measurement,
# deriving a three-valued answer ("applicable", "not_applicable",
# "cannot_be_determined") directly from declared metadata with the explicit
# deciding declaration and reason.
#
# Applicability reporting NEVER ranks methods or claims scientific superiority.
# ==============================================================================

.applicability_data_formats <- c(
  "tabular_wide",
  "tabular_long",
  "tabular_features",
  "measure_list",
  "measure_nd_list",
  "acquisition"
)

.applicability_ndims <- c("1d", "nd")
.applicability_axis_spacings <- c("any", "regular")
.applicability_axis_domains <- c(
  "ft_frequency",
  "time_domain",
  "chromatographic",
  "wavelength",
  "mass_charge",
  "other"
)
.applicability_value_domains <- c("any", "positive", "transmittance")
.applicability_roles <- c(
  "blank",
  "standard",
  "qc",
  "reference",
  "outcome",
  "batch",
  "run_order",
  "dilution",
  "surrogate",
  "calibration"
)
.applicability_columns <- c("peaks", ".peaks")
.applicability_maturities <- c(
  "reference_verified",
  "stable",
  "experimental",
  "superseded"
)

#' Declare applicability metadata for a registered step
#'
#' Constructs a validated `measure_step_applicability` specification describing
#' the structural inputs, required context, effect, preconditions/conflicts,
#' and maturity of a recipe step registered via [register_measure_step()].
#'
#' Declarations are evaluated by [measure_applicable_steps()] to classify each
#' step as `"applicable"`, `"not_applicable"`, or `"cannot_be_determined"` for
#' a given dataset without ranking methods or claiming scientific superiority.
#'
#' @param data_format Character vector of supported input representations: any
#'   subset of `"tabular_wide"`, `"tabular_long"`, `"tabular_features"`,
#'   `"measure_list"`, `"measure_nd_list"`, `"acquisition"`.
#' @param ndim Character vector of supported measurement dimensionalities:
#'   subset of `c("1d", "nd")`.
#' @param axis_spacing Required coordinate spacing: `"any"` or `"regular"`.
#' @param excluded_axis_domains Optional character vector of axis domains for
#'   which the step is physically inapplicable (subset of `"ft_frequency"`,
#'   `"time_domain"`, `"chromatographic"`, `"wavelength"`, `"mass_charge"`,
#'   `"other"`). For example, nonlinear time-warping steps declare
#'   `excluded_axis_domains = "ft_frequency"` because warping a Fourier-transform
#'   frequency axis (`ppm`, `Hz`, `cm^-1`) distorts scalar couplings,
#'   lineshapes, and quantitative integrals.
#' @param min_points Positive integer minimum number of observed points per
#'   measurement.
#' @param min_channels Positive integer minimum number of measurement channels
#'   (e.g., `2L` for multi-channel alignment/ratio/combine steps).
#' @param min_samples Positive integer minimum number of samples required
#'   (e.g., `2L` for cross-sample scaling, MSC, or outlier detection).
#' @param allow_missing_values Logical; whether `NA` signal values are
#'   tolerated without prior imputation.
#' @param value_domain Required signal domain: `"any"`, `"positive"` (strictly
#'   `> 0`), or `"transmittance"` (positive transmittance values).
#' @param required_roles Character vector of required sample/column roles from
#'   `"blank"`, `"standard"`, `"qc"`, `"reference"`, `"outcome"`, `"batch"`,
#'   `"run_order"`, `"dilution"`, `"surrogate"`, `"calibration"`.
#' @param required_columns Character vector of required internal column kinds
#'   (currently subset of `c("peaks", ".peaks")`).
#' @param optional_packages Character vector of optional R packages required
#'   at runtime (e.g., `"dtw"`, `"ptw"`, `"multiway"`, `"reticulate"`).
#' @param effect Single non-blank string summarizing what the step adds or
#'   changes (e.g., `"baseline_correct"`, `"smooth_signal"`, `"detect_peaks"`).
#' @param requires_before Character vector of step categories that must precede
#'   this step (e.g., `"io"`, `"peaks"`).
#' @param conflicts_with Character vector of step names or categories that
#'   conflict with this step.
#' @param maturity Maturity level: `"reference_verified"`, `"stable"`,
#'   `"experimental"`, or `"superseded"`.
#'
#' @return A validated S3 list of class `measure_step_applicability`.
#'
#' @examples
#' measure_step_applicability(
#'   data_format = "measure_list",
#'   ndim = "1d",
#'   axis_spacing = "regular",
#'   min_points = 5L,
#'   allow_missing_values = FALSE,
#'   effect = "smooth_signal",
#'   requires_before = "io",
#'   maturity = "reference_verified"
#' )
#'
#' @seealso [measure_pack_applicability()], [register_measure_step()],
#'   [measure_applicable_steps()]
#' @export
measure_step_applicability <- function(
  data_format = "measure_list",
  ndim = "1d",
  axis_spacing = c("any", "regular"),
  excluded_axis_domains = character(),
  min_points = 1L,
  min_channels = 1L,
  min_samples = 1L,
  allow_missing_values = TRUE,
  value_domain = c("any", "positive", "transmittance"),
  required_roles = character(),
  required_columns = character(),
  optional_packages = character(),
  effect = "transform_signal",
  requires_before = character(),
  conflicts_with = character(),
  maturity = c("stable", "reference_verified", "experimental", "superseded")
) {
  call <- rlang::current_env()
  axis_spacing <- rlang::arg_match(axis_spacing, error_call = call)
  value_domain <- rlang::arg_match(value_domain, error_call = call)
  maturity <- rlang::arg_match(maturity, error_call = call)

  excluded_axis_domains <- .app_check_enum_vec(
    excluded_axis_domains,
    .applicability_axis_domains,
    "excluded_axis_domains",
    allow_empty = TRUE,
    call = call
  )

  data_format <- .app_check_enum_vec(
    data_format,
    .applicability_data_formats,
    "data_format",
    allow_empty = FALSE,
    call = call
  )
  ndim <- .app_check_enum_vec(
    ndim,
    .applicability_ndims,
    "ndim",
    allow_empty = FALSE,
    call = call
  )
  min_points <- .app_check_pos_int(min_points, "min_points", call = call)
  min_channels <- .app_check_pos_int(min_channels, "min_channels", call = call)
  min_samples <- .app_check_pos_int(min_samples, "min_samples", call = call)

  if (
    !is.logical(allow_missing_values) ||
      length(allow_missing_values) != 1L ||
      is.na(allow_missing_values)
  ) {
    cli::cli_abort(
      "{.arg allow_missing_values} must be {.code TRUE} or {.code FALSE}.",
      call = call
    )
  }

  required_roles <- .app_check_enum_vec(
    required_roles,
    .applicability_roles,
    "required_roles",
    allow_empty = TRUE,
    call = call
  )
  required_columns <- .app_check_enum_vec(
    required_columns,
    .applicability_columns,
    "required_columns",
    allow_empty = TRUE,
    call = call
  )
  optional_packages <- .app_check_char_vec(
    optional_packages,
    "optional_packages",
    call = call
  )
  effect <- .vocab_scalar_text(effect, "effect", call = call)
  requires_before <- .app_check_char_vec(
    requires_before,
    "requires_before",
    call = call
  )
  conflicts_with <- .app_check_char_vec(
    conflicts_with,
    "conflicts_with",
    call = call
  )

  structure(
    list(
      input_structure = list(
        data_format = data_format,
        ndim = ndim,
        axis_spacing = axis_spacing,
        excluded_axis_domains = excluded_axis_domains,
        min_points = min_points,
        min_channels = min_channels,
        min_samples = min_samples,
        allow_missing_values = allow_missing_values,
        value_domain = value_domain
      ),
      required_context = list(
        required_roles = required_roles,
        required_columns = required_columns,
        optional_packages = optional_packages
      ),
      effect = effect,
      preconditions = list(
        requires_before = requires_before,
        conflicts_with = conflicts_with
      ),
      maturity = maturity
    ),
    class = "measure_step_applicability"
  )
}

#' Declare applicability metadata for a registered technique pack
#'
#' Constructs a validated `measure_pack_applicability` specification describing
#' which data formats, dimensionalities, techniques, and context roles a
#' technique pack supports when registered via [register_measure_pack()].
#'
#' @param data_formats Character vector of supported input representations from
#'   `"tabular_wide"`, `"tabular_long"`, `"tabular_features"`, `"measure_list"`,
#'   `"measure_nd_list"`, `"acquisition"`.
#' @param ndim Character vector of supported dimensionalities (`"1d"`, `"nd"`).
#' @param required_roles Optional character vector of sample/column roles
#'   typically required by the pack's workflows.
#' @param maturity Pack maturity level: `"reference_verified"`, `"stable"`,
#'   `"experimental"`, or `"superseded"`.
#'
#' @return A validated S3 list of class `measure_pack_applicability`.
#'
#' @examples
#' measure_pack_applicability(
#'   data_formats = c("measure_list", "tabular_long"),
#'   ndim = "1d",
#'   maturity = "stable"
#' )
#'
#' @seealso [measure_step_applicability()], [register_measure_pack()],
#'   [measure_applicable_packs()]
#' @export
measure_pack_applicability <- function(
  data_formats = c("tabular_wide", "tabular_long", "measure_list"),
  ndim = "1d",
  required_roles = character(),
  maturity = c("stable", "reference_verified", "experimental", "superseded")
) {
  call <- rlang::current_env()
  maturity <- rlang::arg_match(maturity, error_call = call)
  data_formats <- .app_check_enum_vec(
    data_formats,
    .applicability_data_formats,
    "data_formats",
    allow_empty = FALSE,
    call = call
  )
  ndim <- .app_check_enum_vec(
    ndim,
    .applicability_ndims,
    "ndim",
    allow_empty = FALSE,
    call = call
  )
  required_roles <- .app_check_enum_vec(
    required_roles,
    .applicability_roles,
    "required_roles",
    allow_empty = TRUE,
    call = call
  )

  structure(
    list(
      data_formats = data_formats,
      ndim = ndim,
      required_roles = required_roles,
      maturity = maturity
    ),
    class = "measure_pack_applicability"
  )
}

#' Determine which registered steps apply to a dataset
#'
#' Evaluates declared applicability metadata for registered steps against a
#' dataset, recipe, measurement record, n-dimensional measurement, or
#' acquisition. Returns every matching step with a three-valued status
#' (`"applicable"`, `"not_applicable"`, or `"cannot_be_determined"`), a plain-
#' language reason, the specific declaration key that decided the status, and
#' the full declaration object used.
#'
#' This function reports **applicability only**. It does not rank methods or
#' claim that one applicable step is scientifically superior to another; rows
#' are returned in deterministic registry order.
#'
#' @param data A data frame (wide-format spectra, long-format measurements, or
#'   a tibble containing `measure_list`/`measure_nd_list` columns), a
#'   [recipes::recipe()], a [measure_record()], a `measure_nd_tbl` or
#'   `measure_nd_list`, or a [measure_acquisition()].
#' @param roles Optional character vector of explicitly declared context roles
#'   available in `data` (subset of `"blank"`, `"standard"`, `"qc"`,
#'   `"reference"`, `"outcome"`, `"batch"`, `"run_order"`, `"dilution"`,
#'   `"surrogate"`, `"calibration"`). Supply `character()` to explicitly declare
#'   that none of those roles are present. When `NULL` (default), roles are
#'   read from a `recipe` or inferred from explicit role columns when present,
#'   and otherwise left undetermined (`"cannot_be_determined"` for steps that
#'   require them).
#' @param axis_spacing Optional explicit axis spacing declaration (`"regular"`
#'   or `"irregular"`). When `NULL`, determined via [measure_axis_info()] for
#'   ingested measurements or left undetermined for raw tabular inputs.
#' @param axis_domain Optional explicit axis physical domain declaration
#'   (one of `"ft_frequency"`, `"time_domain"`, `"chromatographic"`,
#'   `"wavelength"`, `"mass_charge"`, or `"other"`). When `NULL`, inferred from
#'   explicit metadata (`axis_unit`/`axis_name` on `measure_record`, recipe
#'   location column names, or wide spectral column prefixes) without guessing
#'   from raw numeric ranges.
#' @param packs Optional character vector of pack names to filter by.
#' @param categories Optional character vector of step categories to filter by.
#' @param techniques Optional character vector of techniques to filter by.
#' @param check_packages Logical. If `TRUE` (default), steps declaring
#'   `optional_packages` that are not installed are marked `"not_applicable"`.
#'
#' @return A tibble of class `measure_applicability_tbl` with columns:
#'   - `step_name`: Registered step function name.
#'   - `pack_name`: Owning package name.
#'   - `category`: Step category.
#'   - `technique`: Declared technique.
#'   - `status`: One of `"applicable"`, `"not_applicable"`, or
#'     `"cannot_be_determined"`.
#'   - `reason`: Plain-language explanation of the decision.
#'   - `deciding_declaration`: Structured field path that decided `status`.
#'   - `effect`: Declared step effect (or `NA_character_` if undeclared).
#'   - `maturity`: Declared step maturity (or `NA_character_` if undeclared).
#'   - `declarations`: List-column holding the step's
#'     `measure_step_applicability` object (or `NULL`).
#'
#' @examples
#' # Wide-format spectral table
#' wide_df <- tibble::tibble(
#'   sample_id = c("S1", "S2", "S3"),
#'   wn_1000 = c(0.1, 0.2, 0.3),
#'   wn_1004 = c(0.2, 0.4, 0.5),
#'   wn_1008 = c(0.15, 0.3, 0.35)
#' )
#' app <- measure_applicable_steps(wide_df, categories = c("io", "smoothing"))
#' app[, c("step_name", "status", "deciding_declaration")]
#'
#' @seealso [measure_applicable_packs()], [measure_step_applicability()],
#'   [measure_steps()], [check_measure_recipe()]
#' @export
measure_applicable_steps <- function(
  data,
  roles = NULL,
  axis_spacing = NULL,
  axis_domain = NULL,
  packs = NULL,
  categories = NULL,
  techniques = NULL,
  check_packages = TRUE
) {
  call <- rlang::current_env()
  if (!is.null(roles)) {
    roles <- .app_check_enum_vec(
      roles,
      .applicability_roles,
      "roles",
      allow_empty = TRUE,
      call = call
    )
  }
  if (!is.null(axis_spacing)) {
    axis_spacing <- rlang::arg_match(
      axis_spacing,
      c("regular", "irregular"),
      error_call = call
    )
  }
  if (!is.null(axis_domain)) {
    axis_domain <- rlang::arg_match(
      axis_domain,
      .applicability_axis_domains,
      error_call = call
    )
  }
  if (
    !is.logical(check_packages) ||
      length(check_packages) != 1L ||
      is.na(check_packages)
  ) {
    cli::cli_abort(
      "{.arg check_packages} must be {.code TRUE} or {.code FALSE}.",
      call = call
    )
  }

  profile <- .app_inspect_data(
    data = data,
    roles = roles,
    axis_spacing = axis_spacing,
    axis_domain = axis_domain,
    call = call
  )

  steps <- measure_steps(
    packs = packs,
    categories = categories,
    techniques = techniques,
    include_applicability = TRUE
  )

  n <- nrow(steps)
  if (n == 0L) {
    out <- tibble::tibble(
      step_name = character(),
      pack_name = character(),
      category = character(),
      technique = character(),
      status = character(),
      reason = character(),
      deciding_declaration = character(),
      effect = character(),
      maturity = character(),
      declarations = list()
    )
    class(out) <- c("measure_applicability_tbl", class(out))
    return(out)
  }

  statuses <- character(n)
  reasons <- character(n)
  deciders <- character(n)

  for (i in seq_len(n)) {
    decl <- steps$applicability[[i]]
    eval_res <- .app_eval_step(
      step_name = steps$step_name[[i]],
      category = steps$category[[i]],
      decl = decl,
      profile = profile,
      check_packages = check_packages
    )
    statuses[[i]] <- eval_res$status
    reasons[[i]] <- eval_res$reason
    deciders[[i]] <- eval_res$deciding_declaration
  }

  out <- tibble::tibble(
    step_name = steps$step_name,
    pack_name = steps$pack_name,
    category = steps$category,
    technique = steps$technique,
    status = statuses,
    reason = reasons,
    deciding_declaration = deciders,
    effect = steps$effect,
    maturity = steps$maturity,
    declarations = steps$applicability
  )
  attr(out, "data_profile") <- profile
  class(out) <- c("measure_applicability_tbl", class(out))
  out
}

#' Determine which registered technique packs apply to a dataset
#'
#' Evaluates pack-level applicability declarations (and falls back to the
#' aggregate of a pack's registered steps when a pack has no separate pack
#' declaration) against `data`.
#'
#' @inheritParams measure_applicable_steps
#'
#' @return A tibble with columns `pack_name`, `technique`, `version`, `status`,
#'   `reason`, `deciding_declaration`, `n_applicable_steps`, `n_total_steps`,
#'   and `declarations`.
#'
#' @examples
#' nd <- new_measure_nd_tbl(
#'   location_1 = c(1, 2),
#'   location_2 = c(254, 280),
#'   value = c(0.1, 0.5)
#' )
#' measure_applicable_packs(nd)
#'
#' @seealso [measure_applicable_steps()], [measure_pack_applicability()],
#'   [measure_packs()]
#' @export
measure_applicable_packs <- function(
  data,
  roles = NULL,
  axis_spacing = NULL,
  axis_domain = NULL,
  check_packages = TRUE
) {
  call <- rlang::current_env()
  profile <- .app_inspect_data(
    data = data,
    roles = roles,
    axis_spacing = axis_spacing,
    axis_domain = axis_domain,
    call = call
  )
  packs <- measure_packs(include_applicability = TRUE)
  all_steps <- measure_applicable_steps(
    data = data,
    roles = roles,
    axis_spacing = axis_spacing,
    axis_domain = axis_domain,
    check_packages = check_packages
  )

  n <- nrow(packs)
  statuses <- character(n)
  reasons <- character(n)
  deciders <- character(n)
  n_app <- integer(n)
  n_tot <- integer(n)

  for (i in seq_len(n)) {
    pname <- packs$name[[i]]
    p_steps <- all_steps[all_steps$pack_name == pname, , drop = FALSE]
    n_tot[[i]] <- nrow(p_steps)
    n_app[[i]] <- sum(p_steps$status == "applicable")
    decl <- packs$applicability[[i]]

    if (is.null(decl)) {
      if (n_tot[[i]] == 0L) {
        statuses[[i]] <- "cannot_be_determined"
        reasons[[
          i
        ]] <- "Pack has no applicability declaration and no registered steps."
        deciders[[i]] <- "pack.applicability"
      } else if (n_app[[i]] > 0L) {
        statuses[[i]] <- "applicable"
        reasons[[i]] <- paste0(
          n_app[[i]],
          " of ",
          n_tot[[i]],
          " registered pack steps apply to this dataset."
        )
        deciders[[i]] <- "pack.steps"
      } else if (any(p_steps$status == "cannot_be_determined")) {
        statuses[[i]] <- "cannot_be_determined"
        reasons[[
          i
        ]] <- "Pack step applicability requires additional declared context."
        deciders[[i]] <- "pack.steps"
      } else {
        statuses[[i]] <- "not_applicable"
        reasons[[
          i
        ]] <- "No registered steps in this pack apply to this dataset."
        deciders[[i]] <- "pack.steps"
      }
      next
    }

    if (!any(profile$data_formats %in% decl$data_formats)) {
      statuses[[i]] <- "not_applicable"
      reasons[[i]] <- paste0(
        "Pack supports data_formats [",
        paste(decl$data_formats, collapse = ", "),
        "], but input is [",
        paste(profile$data_formats, collapse = ", "),
        "]."
      )
      deciders[[i]] <- "pack.data_formats"
    } else if (!is.na(profile$ndim) && !(profile$ndim %in% decl$ndim)) {
      statuses[[i]] <- "not_applicable"
      reasons[[i]] <- paste0(
        "Pack supports dimensionality [",
        paste(decl$ndim, collapse = ", "),
        "], but input is ",
        profile$ndim,
        "."
      )
      deciders[[i]] <- "pack.ndim"
    } else if (length(decl$required_roles) > 0L) {
      role_eval <- .app_eval_roles(decl$required_roles, profile)
      statuses[[i]] <- role_eval$status
      reasons[[i]] <- role_eval$reason %||%
        "All declared pack applicability requirements are satisfied."
      deciders[[i]] <- if (identical(role_eval$status, "applicable")) {
        "all_declared_requirements_met"
      } else {
        "pack.required_roles"
      }
    } else {
      statuses[[i]] <- "applicable"
      reasons[[
        i
      ]] <- "All declared pack applicability requirements are satisfied."
      deciders[[i]] <- "all_declared_requirements_met"
    }
  }

  tibble::tibble(
    pack_name = packs$name,
    technique = packs$technique,
    version = packs$version,
    status = statuses,
    reason = reasons,
    deciding_declaration = deciders,
    n_applicable_steps = n_app,
    n_total_steps = n_tot,
    declarations = packs$applicability
  )
}

#' @rdname measure_applicable_steps
#' @param x A `measure_applicability_tbl` object.
#' @param ... Additional arguments forwarded to tibble printing.
#' @export
print.measure_applicability_tbl <- function(x, ...) {
  n_app <- sum(x$status == "applicable")
  n_not <- sum(x$status == "not_applicable")
  n_unk <- sum(x$status == "cannot_be_determined")
  cat(
    "<measure_applicability_tbl [",
    n_app,
    " applicable | ",
    n_not,
    " not applicable | ",
    n_unk,
    " undetermined]>\n",
    sep = ""
  )
  NextMethod()
}

#' @rdname measure_applicable_steps
#' @param object A `measure_applicability_tbl` object.
#' @export
summary.measure_applicability_tbl <- function(object, ...) {
  tibble::tibble(
    status = c("applicable", "not_applicable", "cannot_be_determined"),
    n_steps = c(
      sum(object$status == "applicable"),
      sum(object$status == "not_applicable"),
      sum(object$status == "cannot_be_determined")
    )
  )
}

# ==============================================================================
# Internal Inspection & Evaluation Helpers
# ==============================================================================

.app_check_enum_vec <- function(
  x,
  allowed,
  arg,
  allow_empty = FALSE,
  call = rlang::caller_env()
) {
  if (is.null(x)) {
    x <- character()
  }
  if (!is.character(x) || !is.null(dim(x)) || is.object(x)) {
    cli::cli_abort("{.arg {arg}} must be a character vector.", call = call)
  }
  if (!allow_empty && length(x) == 0L) {
    cli::cli_abort("{.arg {arg}} must contain at least one value.", call = call)
  }
  if (anyNA(x)) {
    cli::cli_abort("{.arg {arg}} must not contain missing values.", call = call)
  }
  bad <- setdiff(x, allowed)
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "Unsupported {cli::qty(bad)}value{?s} in {.arg {arg}}: {.val {bad}}.",
        "i" = "Allowed values: {.val {allowed}}."
      ),
      call = call
    )
  }
  unique(x)
}

.app_check_pos_int <- function(x, arg, call = rlang::caller_env()) {
  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      is.na(x) ||
      !is.finite(x) ||
      x < 1 ||
      x != trunc(x)
  ) {
    cli::cli_abort("{.arg {arg}} must be a positive whole number.", call = call)
  }
  as.integer(x)
}

.app_check_char_vec <- function(x, arg, call = rlang::caller_env()) {
  if (is.null(x) || length(x) == 0L) {
    return(character())
  }
  if (!is.character(x) || !is.null(dim(x)) || is.object(x) || anyNA(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a character vector without missing values.",
      call = call
    )
  }
  unique(x)
}

.app_non_feature_numeric_cols <- c(
  "run_order",
  "injection_order",
  "order",
  "dilution",
  "dilution_factor",
  "location",
  "wavenumber",
  "wavelength",
  "rt",
  "retention_time",
  "time",
  "mz",
  "ppm",
  "channel"
)

.app_combine_bool_all_true <- function(vals) {
  if (length(vals) == 0L) {
    return(NA)
  }
  if (any(vapply(vals, isFALSE, logical(1)))) {
    return(FALSE)
  }
  if (anyNA(vals)) {
    return(NA)
  }
  TRUE
}

.app_combine_bool_any_true <- function(vals) {
  if (length(vals) == 0L) {
    return(NA)
  }
  if (any(vapply(vals, isTRUE, logical(1)))) {
    return(TRUE)
  }
  if (anyNA(vals)) {
    return(NA)
  }
  FALSE
}

.app_combine_spacing <- function(spacings) {
  if (length(spacings) == 0L) {
    return(NA_character_)
  }
  if (any(!is.na(spacings) & spacings == "irregular")) {
    return("irregular")
  }
  if (anyNA(spacings)) {
    return(NA_character_)
  }
  "regular"
}

.app_safe_min <- function(x) {
  x <- x[!is.na(x) & is.finite(x)]
  if (length(x) == 0L) {
    return(NA_real_)
  }
  min(x)
}

.app_combine_min_value <- function(vals) {
  vals <- vals[!is.na(vals) & is.finite(vals)]
  if (length(vals) == 0L) {
    return(NA_real_)
  }
  min(vals)
}

.app_scalar_feature_cols <- function(
  data,
  exclude_cols = character(),
  id_cols = character(),
  outcome_cols = character()
) {
  if (!is.data.frame(data) || ncol(data) == 0L) {
    return(character())
  }
  is_num <- vapply(data, is.numeric, logical(1))
  candidates <- names(data)[is_num]
  skip_cols <- unique(c(
    find_measure_cols(data),
    find_measure_nd_cols(data),
    exclude_cols,
    id_cols,
    outcome_cols
  ))
  candidates <- setdiff(candidates, skip_cols)
  candidates[!(tolower(candidates) %in% .app_non_feature_numeric_cols)]
}

.app_inspect_nd_list <- function(nd_list) {
  out <- list(
    n_points_min = NA_integer_,
    has_missing_values = NA,
    all_positive = NA,
    min_value = NA_real_
  )
  if (length(nd_list) == 0L) {
    return(out)
  }
  out$n_points_min <- min(vapply(nd_list, nrow, integer(1)))
  out$has_missing_values <- any(vapply(
    nd_list,
    function(m) anyNA(m$value),
    logical(1)
  ))
  out$all_positive <- all(vapply(
    nd_list,
    function(m) {
      v <- m$value[!is.na(m$value)]
      length(v) > 0L && all(v > 0)
    },
    logical(1)
  ))
  out$min_value <- .app_combine_min_value(vapply(
    nd_list,
    function(m) .app_safe_min(m$value),
    numeric(1)
  ))
  out
}

.app_long_group_stats <- function(data, id_cols) {
  if (
    length(id_cols) == 0L ||
      !all(id_cols %in% names(data)) ||
      nrow(data) == 0L
  ) {
    return(list(n_samples = NA_integer_, n_points_min = NA_integer_))
  }
  if (length(id_cols) == 1L) {
    keys <- as.character(data[[id_cols[[1L]]]])
  } else {
    keys <- do.call(paste, c(lapply(data[id_cols], as.character), sep = "\r"))
  }
  counts <- tabulate(match(keys, unique(keys)))
  list(
    n_samples = length(counts),
    n_points_min = as.integer(min(counts))
  )
}

.app_eval_recipe_selector <- function(quos, template, var_info) {
  if (is.null(quos) || length(quos) == 0L || !is.data.frame(template)) {
    return(character())
  }
  tryCatch(
    recipes::recipes_eval_select(quos, template, var_info),
    error = function(e) character()
  )
}

.app_classify_axis_domain <- function(
  axis_names = character(),
  axis_units = character(),
  col_types = character()
) {
  clean <- function(x) {
    if (is.null(x) || length(x) == 0L) {
      return(character())
    }
    x <- tolower(trimws(as.character(stats::na.omit(x))))
    x[nzchar(x)]
  }
  u <- clean(axis_units)
  nm <- clean(axis_names)
  ct <- clean(col_types)

  ft_units <- c(
    "ppm",
    "hz",
    "khz",
    "mhz",
    "1/cm",
    "cm-1",
    "cm^-1",
    "cm**-1",
    "cm\u207b\u00b9",
    "wavenumber",
    "wavenumbers",
    "kaiser"
  )
  ft_names <- c(
    "ppm",
    "chemical_shift",
    "chemical shift",
    "chemical_shift_ppm",
    "shift_ppm",
    "delta_ppm",
    "wavenumber",
    "wavenumbers",
    "cm_1",
    "cm1",
    "frequency",
    "frequency_hz",
    "freq_hz",
    "hz",
    "raman_shift",
    "raman shift"
  )
  if (
    any(u %in% ft_units) ||
      any(nm %in% ft_names) ||
      any(ct %in% c("ppm", "wavenumber"))
  ) {
    return("ft_frequency")
  }

  td_names <- c(
    "acquisition_time",
    "acquisition time",
    "fid_time",
    "time_domain",
    "interferogram",
    "optical_path_difference"
  )
  if (any(nm %in% td_names)) {
    return("time_domain")
  }

  chrom_names <- c(
    "retention_time",
    "retention time",
    "rt",
    "elution_time",
    "elution_volume",
    "migration_time"
  )
  if (any(nm %in% chrom_names) || any(ct %in% c("retention_time"))) {
    return("chromatographic")
  }

  wl_units <- c("nm", "um", "micrometer", "micrometers", "angstrom")
  wl_names <- c("wavelength", "wavelength_nm")
  if (
    any(u %in% wl_units) ||
      any(nm %in% wl_names) ||
      any(ct %in% c("wavelength"))
  ) {
    return("wavelength")
  }

  mz_units <- c("m/z", "mz", "da", "dalton", "th", "thomson")
  mz_names <- c("mz", "m_z", "mass_charge", "mass_to_charge")
  if (
    any(u %in% mz_units) ||
      any(nm %in% mz_names) ||
      any(ct %in% c("mz"))
  ) {
    return("mass_charge")
  }

  NA_character_
}

.app_axis_domain_from_attr <- function(x) {
  dom <- attr(x, "measure_axis_domain", exact = TRUE)
  if (
    is.character(dom) &&
      length(dom) == 1L &&
      dom %in% .applicability_axis_domains
  ) {
    return(dom)
  }
  .app_classify_axis_domain(
    axis_names = attr(x, "axis_name", exact = TRUE),
    axis_units = attr(x, "axis_unit", exact = TRUE)
  )
}

.app_inspect_data <- function(
  data,
  roles = NULL,
  axis_spacing = NULL,
  axis_domain = NULL,
  call = rlang::caller_env()
) {
  if (inherits(data, "measure_nmr_fid_result")) {
    return(.app_inspect_data(
      data = data$record,
      roles = roles,
      axis_spacing = axis_spacing,
      axis_domain = axis_domain %||% "ft_frequency",
      call = call
    ))
  }

  explicit_roles <- !is.null(roles)
  profile <- list(
    data_formats = character(),
    ndim = NA_character_,
    axis_spacing = axis_spacing %||% NA_character_,
    axis_domain = axis_domain %||% NA_character_,
    n_points_min = NA_integer_,
    n_channels = NA_integer_,
    n_samples = NA_integer_,
    has_missing_values = NA,
    all_positive = NA,
    min_value = NA_real_,
    has_peaks = FALSE,
    history_known = FALSE,
    roles_complete = explicit_roles,
    present_roles = roles %||% character(),
    known_absent_roles = character(),
    existing_steps = character(),
    existing_categories = character(),
    has_output_step = FALSE
  )

  # Case 1: recipes::recipe object
  if (inherits(data, "recipe")) {
    profile$history_known <- TRUE
    var_info <- data$var_info
    step_classes <- vapply(
      data$steps,
      function(s) {
        cls <- class(s)
        hit <- cls[startsWith(cls, "step_measure_")]
        if (length(hit) > 0L) hit[[1L]] else cls[[1L]]
      },
      character(1)
    )
    profile$existing_steps <- step_classes

    # Determine declared ID and outcome columns strictly from recipe metadata
    id_cols <- character()
    outcome_cols <- character()
    r_vals <- character()
    if (is.data.frame(var_info) && "role" %in% names(var_info)) {
      r_vals <- unique(stats::na.omit(var_info$role))
      if ("variable" %in% names(var_info)) {
        id_cols <- var_info$variable[
          !is.na(var_info$role) & var_info$role == "id"
        ]
        outcome_cols <- var_info$variable[
          !is.na(var_info$role) & var_info$role == "outcome"
        ]
      }
    }

    if (!explicit_roles) {
      # Outcome comes strictly from recipe metadata, never column-name guessing
      if ("outcome" %in% r_vals) {
        profile$present_roles <- unique(c(profile$present_roles, "outcome"))
      } else if (is.data.frame(var_info) && "role" %in% names(var_info)) {
        profile$known_absent_roles <- unique(c(
          profile$known_absent_roles,
          "outcome"
        ))
      }

      non_outcome_recipe_roles <- setdiff(
        intersect(r_vals, .applicability_roles),
        "outcome"
      )
      inferred_col_roles <- if (is.data.frame(data$template)) {
        .app_detect_column_roles(data$template, include_outcome = FALSE)
      } else {
        character()
      }
      profile$present_roles <- unique(c(
        profile$present_roles,
        non_outcome_recipe_roles,
        inferred_col_roles
      ))
    }

    # Inspect base template and propagate ordered recipe step prefix
    reg <- .measure_registry$steps
    base_prof <- if (is.data.frame(data$template)) {
      .app_inspect_data_frame(
        data$template,
        axis_spacing = axis_spacing,
        id_cols = id_cols
      )
    } else {
      NULL
    }

    m1_cols <- if (is.data.frame(data$template)) {
      mnd_tmp <- find_measure_nd_cols(data$template)
      setdiff(find_measure_cols(data$template), mnd_tmp)
    } else {
      character()
    }
    mnd_cols <- if (is.data.frame(data$template)) {
      find_measure_nd_cols(data$template)
    } else {
      character()
    }
    has_pre_ingested <- length(m1_cols) > 0L || length(mnd_cols) > 0L
    consumed_cols <- character()
    col_missing <- list()
    col_all_na <- list()
    if (is.data.frame(data$template)) {
      for (col in m1_cols) {
        col_missing[[col]] <- .app_inspect_measure_list(
          data$template[[col]]
        )$has_missing_values
        col_all_na[[col]] <- any(vapply(
          data$template[[col]],
          function(m) length(m$value) > 0L && all(is.na(m$value)),
          logical(1)
        ))
      }
      for (col in mnd_cols) {
        col_missing[[col]] <- .app_inspect_nd_list(
          data$template[[col]]
        )$has_missing_values
        col_all_na[[col]] <- any(vapply(
          data$template[[col]],
          function(m) length(m$value) > 0L && all(is.na(m$value)),
          logical(1)
        ))
      }
    }

    if (!is.null(base_prof)) {
      profile$n_samples <- base_prof$n_samples
      profile$n_points_min <- base_prof$n_points_min
      profile$has_missing_values <- base_prof$has_missing_values
      profile$all_positive <- base_prof$all_positive
      profile$min_value <- base_prof$min_value
      profile$axis_spacing <- axis_spacing %||% base_prof$axis_spacing
      if (is.na(profile$axis_domain)) {
        profile$axis_domain <- base_prof$axis_domain %||% NA_character_
      }
      profile$has_peaks <- base_prof$has_peaks
    }

    seen_categories <- if (has_pre_ingested) "io" else character()
    has_output <- FALSE
    has_input_1d <- FALSE
    has_input_nd <- FALSE
    in_pts <- integer()
    in_missing <- logical()
    in_pos <- logical()
    in_min_val <- numeric()
    has_extracted_features <- FALSE

    for (k in seq_along(data$steps)) {
      st <- data$steps[[k]]
      sname <- step_classes[[k]]
      reg_idx <- match(sname, reg$step_name)
      scat <- if (!is.na(reg_idx)) reg$category[[reg_idx]] else NA_character_
      spack <- if (!is.na(reg_idx)) reg$pack_name[[reg_idx]] else NA_character_
      s_app <- if (!is.na(spack)) {
        .measure_registry$step_applicability[[paste0(spack, "::", sname)]]
      } else {
        NULL
      }
      seffect <- if (!is.null(s_app)) s_app$effect else NA_character_
      if (!is.na(scat)) {
        seen_categories <- unique(c(seen_categories, scat))
      }

      if (identical(sname, "step_measure_input_long")) {
        has_output <- FALSE
        col_out <- st$col_name %||% ".measures"
        loc_cols <- .app_eval_recipe_selector(
          st$location,
          data$template,
          var_info
        )
        if (is.na(profile$axis_domain) && length(loc_cols) > 0L) {
          profile$axis_domain <- .app_classify_axis_domain(
            axis_names = loc_cols
          )
        }
        val_cols <- .app_eval_recipe_selector(st$terms, data$template, var_info)
        consumed_cols <- unique(c(consumed_cols, loc_cols, val_cols))
        is_nd <- if (length(loc_cols) > 0L) {
          length(loc_cols) > 1L
        } else {
          !is.null(st$location) && length(st$location) > 1L
        }
        if (is_nd) {
          mnd_cols <- unique(c(mnd_cols, col_out))
          has_input_nd <- TRUE
          if (is.null(axis_spacing)) {
            profile$axis_spacing <- NA_character_
          }
        } else {
          m1_cols <- unique(c(m1_cols, col_out))
          has_input_1d <- TRUE
        }
        if (is.data.frame(data$template)) {
          g_stats <- .app_long_group_stats(data$template, id_cols)
          profile$n_samples <- g_stats$n_samples
          if (!is.na(g_stats$n_points_min)) {
            in_pts <- c(in_pts, g_stats$n_points_min)
          }
          if (
            length(val_cols) > 0L && val_cols[[1L]] %in% names(data$template)
          ) {
            v <- data$template[[val_cols[[1L]]]]
            if (is.numeric(v)) {
              col_na <- anyNA(v)
              in_missing <- c(in_missing, col_na)
              col_missing[[col_out]] <- col_na
              if (
                length(id_cols) > 0L && all(id_cols %in% names(data$template))
              ) {
                grp <- interaction(
                  data$template[, id_cols, drop = FALSE],
                  drop = TRUE
                )
                col_all_na[[col_out]] <- any(vapply(
                  split(v, grp),
                  function(gv) length(gv) > 0L && all(is.na(gv)),
                  logical(1)
                ))
              } else if (length(v) > 0L && all(is.na(v))) {
                col_all_na[[col_out]] <- TRUE
              } else if (!col_na) {
                col_all_na[[col_out]] <- FALSE
              } else {
                col_all_na[[col_out]] <- NA
              }
              fv <- v[!is.na(v)]
              in_pos <- c(in_pos, length(fv) > 0L && all(fv > 0))
              in_min_val <- c(in_min_val, .app_safe_min(fv))
            } else {
              col_missing[[col_out]] <- NA
              col_all_na[[col_out]] <- NA
            }
          } else {
            col_missing[[col_out]] <- NA
            col_all_na[[col_out]] <- NA
          }
        } else {
          col_missing[[col_out]] <- NA
          col_all_na[[col_out]] <- NA
        }
        if (length(m1_cols) + length(mnd_cols) == 1L) {
          profile$n_points_min <- if (length(in_pts) > 0L) {
            min(in_pts)
          } else {
            NA_integer_
          }
          profile$has_missing_values <- .app_combine_bool_any_true(in_missing)
          profile$all_positive <- .app_combine_bool_all_true(in_pos)
          profile$min_value <- .app_combine_min_value(in_min_val)
        } else if (length(in_pts) > 0L || length(in_missing) > 0L) {
          profile$n_points_min <- if (length(in_pts) > 0L) {
            min(in_pts)
          } else {
            profile$n_points_min
          }
          if (length(in_missing) > 0L) {
            profile$has_missing_values <- .app_combine_bool_any_true(c(
              profile$has_missing_values,
              in_missing
            ))
          }
          if (length(in_pos) > 0L) {
            profile$all_positive <- .app_combine_bool_all_true(c(
              profile$all_positive,
              in_pos
            ))
          }
          if (length(in_min_val) > 0L) {
            profile$min_value <- .app_combine_min_value(c(
              profile$min_value,
              in_min_val
            ))
          }
        }
        next
      }

      if (identical(sname, "step_measure_input_wide")) {
        has_output <- FALSE
        col_out <- st$col_name %||% ".measures"
        wide_cols <- .app_eval_recipe_selector(
          st$terms,
          data$template,
          var_info
        )
        if (length(wide_cols) == 0L && is.data.frame(data$template)) {
          col_info <- measure_identify_columns(data$template)
          wide_cols <- col_info$column[col_info$type != "other"]
        }
        if (
          is.na(profile$axis_domain) &&
            is.data.frame(data$template) &&
            length(wide_cols) > 0L
        ) {
          w_info <- measure_identify_columns(data$template[,
            wide_cols,
            drop = FALSE
          ])
          profile$axis_domain <- .app_classify_axis_domain(
            col_types = w_info$type
          )
        }
        consumed_cols <- unique(c(consumed_cols, wide_cols))
        m1_cols <- unique(c(m1_cols, col_out))
        has_input_1d <- TRUE
        if (is.data.frame(data$template) && length(wide_cols) > 0L) {
          mat <- as.matrix(data$template[, wide_cols, drop = FALSE])
          col_na <- anyNA(mat)
          in_pts <- c(in_pts, length(wide_cols))
          in_missing <- c(in_missing, col_na)
          col_missing[[col_out]] <- col_na
          col_all_na[[col_out]] <- if (nrow(mat) > 0L && ncol(mat) > 0L) {
            any(apply(is.na(mat), 1L, all))
          } else {
            FALSE
          }
          fv <- mat[!is.na(mat)]
          in_pos <- c(in_pos, length(fv) > 0L && all(fv > 0))
          in_min_val <- c(in_min_val, .app_safe_min(fv))
          profile$n_points_min <- min(in_pts)
          profile$has_missing_values <- .app_combine_bool_any_true(in_missing)
          profile$all_positive <- .app_combine_bool_all_true(in_pos)
          profile$min_value <- .app_combine_min_value(in_min_val)
        } else {
          col_missing[[col_out]] <- NA
          col_all_na[[col_out]] <- NA
        }
        next
      }

      if (
        sname %in% c("step_measure_output_wide", "step_measure_output_long")
      ) {
        has_output <- TRUE
        m1_cols <- character()
        mnd_cols <- character()
        col_missing <- list()
        col_all_na <- list()
        next
      }

      if (
        sname %in%
          c(
            "step_measure_parafac",
            "step_measure_tucker",
            "step_measure_mcr_als"
          )
      ) {
        target_nd <- .app_eval_recipe_selector(
          st$terms,
          data$template,
          var_info
        )
        if (length(target_nd) == 0L) {
          col_missing[mnd_cols] <- NULL
          col_all_na[mnd_cols] <- NULL
          mnd_cols <- character()
        } else {
          drop_nd <- intersect(mnd_cols, target_nd)
          col_missing[drop_nd] <- NULL
          col_all_na[drop_nd] <- NULL
          mnd_cols <- setdiff(mnd_cols, target_nd)
        }
        has_extracted_features <- TRUE
        next
      }

      if (identical(sname, "step_measure_channel_combine")) {
        src_cols <- .app_eval_recipe_selector(
          st$terms,
          data$template,
          var_info
        )
        if (length(src_cols) == 0L) {
          src_cols <- m1_cols
        }
        src_missing <- .app_combine_bool_any_true(vapply(
          src_cols,
          function(c) col_missing[[c]] %||% NA,
          logical(1)
        ))
        src_all_na <- .app_combine_bool_any_true(vapply(
          src_cols,
          function(c) col_all_na[[c]] %||% NA,
          logical(1)
        ))
        if (!isFALSE(st$remove_original)) {
          m1_cols <- setdiff(m1_cols, src_cols)
          col_missing[src_cols] <- NULL
          col_all_na[src_cols] <- NULL
        }
        out_col <- st$output_col %||% ".measures"
        col_missing[[out_col]] <- src_missing
        col_all_na[[out_col]] <- src_all_na
        if (identical(st$strategy, "stack")) {
          mnd_cols <- unique(c(mnd_cols, out_col))
          if (is.null(axis_spacing)) {
            profile$axis_spacing <- NA_character_
          }
        } else {
          m1_cols <- unique(c(m1_cols, out_col))
          if (identical(st$strategy, "concat")) {
            profile$n_points_min <- NA_integer_
            if (is.null(axis_spacing)) {
              profile$axis_spacing <- NA_character_
            }
          }
        }
        all_active <- unique(c(m1_cols, mnd_cols))
        if (length(all_active) > 0L) {
          profile$has_missing_values <- .app_combine_bool_any_true(vapply(
            all_active,
            function(c) col_missing[[c]] %||% NA,
            logical(1)
          ))
        }
        profile$all_positive <- NA
        profile$min_value <- NA_real_
        next
      }

      if (identical(sname, "step_measure_channel_ratio")) {
        num <- st$numerator
        den <- st$denominator
        out_cols <- st$output_cols
        if (
          is.null(out_cols) &&
            length(num) > 0L &&
            length(den) > 0L &&
            length(num) == length(den)
        ) {
          out_cols <- paste0(st$output_prefix %||% "ratio_", num, "_", den)
        }
        if (length(out_cols) > 0L && length(out_cols) == length(num)) {
          for (idx in seq_along(out_cols)) {
            col_missing[[out_cols[[idx]]]] <- .app_combine_bool_any_true(c(
              col_missing[[num[[idx]]]] %||% NA,
              col_missing[[den[[idx]]]] %||% NA
            ))
            col_all_na[[out_cols[[idx]]]] <- .app_combine_bool_any_true(c(
              col_all_na[[num[[idx]]]] %||% NA,
              col_all_na[[den[[idx]]]] %||% NA
            ))
          }
        }
        if (isTRUE(st$remove_original)) {
          removed <- unique(c(num, den))
          m1_cols <- setdiff(m1_cols, removed)
          col_missing[removed] <- NULL
          col_all_na[removed] <- NULL
        }
        if (length(out_cols) > 0L) {
          m1_cols <- unique(c(m1_cols, out_cols))
        }
        all_active <- unique(c(m1_cols, mnd_cols))
        if (length(all_active) > 0L) {
          profile$has_missing_values <- .app_combine_bool_any_true(vapply(
            all_active,
            function(c) col_missing[[c]] %||% NA,
            logical(1)
          ))
        }
        profile$all_positive <- NA
        profile$min_value <- NA_real_
        next
      }

      if (identical(sname, "step_measure_peaks_to_table")) {
        m1_cols <- character()
        mnd_cols <- character()
        col_missing <- list()
        col_all_na <- list()
        profile$has_peaks <- FALSE
        has_extracted_features <- TRUE
        next
      }

      if (
        sname %in%
          c(
            "step_measure_integrals",
            "step_measure_ratios",
            "step_measure_moments"
          )
      ) {
        has_extracted_features <- TRUE
        next
      }

      if (identical(sname, "step_measure_impute")) {
        all_m_cols <- unique(c(m1_cols, mnd_cols))
        imputed_state <- if (is.null(st$max_gap) || is.infinite(st$max_gap)) {
          FALSE
        } else {
          NA
        }
        target_cols <- if (is.null(st$measures)) {
          all_m_cols
        } else {
          intersect(all_m_cols, st$measures)
        }
        for (tc in target_cols) {
          if (isTRUE(col_all_na[[tc]])) {
            col_missing[[tc]] <- TRUE
          } else if (
            is.na(col_all_na[[tc]] %||% NA) && isTRUE(col_missing[[tc]])
          ) {
            col_missing[[tc]] <- NA
          } else {
            col_missing[[tc]] <- imputed_state
          }
        }
        if (length(all_m_cols) > 0L) {
          profile$has_missing_values <- .app_combine_bool_any_true(vapply(
            all_m_cols,
            function(c) col_missing[[c]] %||% NA,
            logical(1)
          ))
        } else if (is.null(st$measures)) {
          profile$has_missing_values <- imputed_state
        } else {
          profile$has_missing_values <- NA
        }
        next
      }

      if (
        sname %in%
          c("step_measure_peaks_detect", "step_sec_peaks_detect") ||
          identical(seffect, "detect_peaks")
      ) {
        profile$has_peaks <- TRUE
      }

      # Transformations may alter sign/positivity
      if (identical(sname, "step_measure_transmittance")) {
        profile$all_positive <- TRUE
        profile$min_value <- NA_real_
      } else if (
        !is.na(scat) &&
          scat %in%
            c(
              "baseline",
              "smoothing",
              "normalization",
              "scaling",
              "spectral",
              "augmentation",
              "reference",
              "drift",
              "general",
              "channel"
            )
      ) {
        profile$all_positive <- NA
        profile$min_value <- NA_real_
      }

      # Axis-modifying steps invalidate point count and/or spacing
      if (
        sname %in%
          c(
            "step_measure_trim",
            "step_measure_exclude",
            "step_measure_resample",
            "step_measure_interpolate",
            "step_measure_bin",
            "step_measure_calibrate_x",
            "step_measure_align_shift",
            "step_measure_align_reference",
            "step_measure_align_dtw",
            "step_measure_align_ptw",
            "step_measure_align_cow",
            "step_measure_align_icoshift",
            "step_measure_channel_align"
          )
      ) {
        profile$n_points_min <- NA_integer_
        if (
          is.null(axis_spacing) &&
            !(sname %in% c("step_measure_trim"))
        ) {
          profile$axis_spacing <- NA_character_
        }
      }
    }

    profile$existing_categories <- seen_categories
    profile$has_output_step <- has_output

    total_channels <- length(m1_cols) + length(mnd_cols)
    scalar_feats <- if (is.data.frame(data$template)) {
      .app_scalar_feature_cols(
        data$template,
        exclude_cols = consumed_cols,
        id_cols = id_cols,
        outcome_cols = outcome_cols
      )
    } else {
      character()
    }
    if (total_channels > 0L) {
      fmts <- character()
      if (length(mnd_cols) > 0L) {
        fmts <- c(fmts, "measure_nd_list")
      }
      if (length(m1_cols) > 0L) {
        fmts <- c(fmts, "measure_list")
      }
      if (length(scalar_feats) > 0L || has_extracted_features) {
        fmts <- c(fmts, "tabular_features")
      }
      profile$data_formats <- unique(fmts)
      profile$ndim <- if (length(mnd_cols) > 0L && length(m1_cols) == 0L) {
        "nd"
      } else if (length(m1_cols) > 0L && length(mnd_cols) == 0L) {
        "1d"
      } else {
        NA_character_
      }
      profile$n_channels <- total_channels
    } else if (has_output) {
      last_out <- step_classes[
        max(which(
          step_classes %in%
            c("step_measure_output_wide", "step_measure_output_long")
        ))
      ]
      if (identical(last_out, "step_measure_output_wide")) {
        profile$data_formats <- c("tabular_wide", "tabular_features")
      } else {
        profile$data_formats <- "tabular_long"
      }
      profile$ndim <- "1d"
      profile$n_channels <- NA_integer_
    } else if (has_extracted_features) {
      profile$data_formats <- "tabular_features"
      profile$ndim <- "1d"
      profile$n_channels <- NA_integer_
    } else if (!is.null(base_prof)) {
      profile$data_formats <- base_prof$data_formats
      profile$ndim <- base_prof$ndim
      profile$n_channels <- base_prof$n_channels
    }

    return(profile)
  }

  # Case 2: measure_acquisition
  if (is_measure_acquisition(data)) {
    validate_measure_acquisition(data)
    profile$data_formats <- "acquisition"
    profile$ndim <- if (nrow(data$arrays) > 0L) "nd" else "1d"
    profile$n_samples <- nrow(data$record$samples)
    profile$n_channels <- nrow(data$record$channels)
    if (nrow(data$record$curves) > 0L) {
      if (is.na(profile$axis_domain)) {
        profile$axis_domain <- .app_classify_axis_domain(
          axis_names = data$record$curves$axis_name,
          axis_units = data$record$curves$axis_unit
        )
      }
      m_info <- .app_inspect_measure_list(
        data$record$curves$.measures,
        axis_spacing = axis_spacing
      )
      profile$axis_spacing <- axis_spacing %||% m_info$axis_spacing
      profile$n_points_min <- m_info$n_points_min
      profile$has_missing_values <- m_info$has_missing_values
      profile$all_positive <- m_info$all_positive
      profile$min_value <- m_info$min_value
    }
    return(profile)
  }

  # Case 3: measure_record
  if (is_measure_record(data)) {
    validate_measure_record(data)
    profile$data_formats <- "measure_list"
    profile$ndim <- "1d"
    profile$n_samples <- nrow(data$samples)
    profile$n_channels <- nrow(data$channels)
    if (nrow(data$curves) > 0L) {
      if (is.na(profile$axis_domain)) {
        profile$axis_domain <- .app_classify_axis_domain(
          axis_names = data$curves$axis_name,
          axis_units = data$curves$axis_unit
        )
      }
      m_info <- .app_inspect_measure_list(
        data$curves$.measures,
        axis_spacing = axis_spacing
      )
      profile$axis_spacing <- m_info$axis_spacing
      profile$n_points_min <- m_info$n_points_min
      profile$has_missing_values <- m_info$has_missing_values
      profile$all_positive <- m_info$all_positive
      profile$min_value <- m_info$min_value
    }
    # Check if sample_role annotations are attached (#231 integration!)
    if (!explicit_roles) {
      ann <- measure_annotations(data)
      if (nrow(ann) > 0L && any(ann$element == "sample_role")) {
        role_map <- measure_role_vocabulary_map()
        ann_roles <- ann[ann$element == "sample_role", , drop = FALSE]
        matched <- role_map$role[match(ann_roles$term_id, role_map$term_id)]
        matched <- intersect(stats::na.omit(matched), .applicability_roles)
        if (length(matched) > 0L) {
          profile$present_roles <- unique(c(profile$present_roles, matched))
        }
      }
    }
    return(profile)
  }

  # Case 4: standalone measure_nd_tbl or measure_nd_list
  if (inherits(data, "measure_nd_tbl") || inherits(data, "measure_nd_list")) {
    profile$data_formats <- "measure_nd_list"
    profile$ndim <- "nd"
    profile$n_channels <- 1L
    if (inherits(data, "measure_nd_tbl")) {
      profile$n_samples <- 1L
      profile$n_points_min <- nrow(data)
      profile$has_missing_values <- anyNA(data$value)
      finite_vals <- data$value[!is.na(data$value)]
      profile$all_positive <- length(finite_vals) > 0L && all(finite_vals > 0)
      profile$min_value <- .app_safe_min(finite_vals)
    } else {
      profile$n_samples <- length(data)
      nd_info <- .app_inspect_nd_list(data)
      profile$n_points_min <- nd_info$n_points_min
      profile$has_missing_values <- nd_info$has_missing_values
      profile$all_positive <- nd_info$all_positive
      profile$min_value <- nd_info$min_value
    }
    return(profile)
  }

  # Case 5: standalone measure_tbl or measure_list
  if (is_measure_tbl(data) || is_measure_list(data)) {
    if (is.na(profile$axis_domain)) {
      profile$axis_domain <- .app_axis_domain_from_attr(data)
    }
    ml <- if (is_measure_tbl(data)) new_measure_list(list(data)) else data
    profile$data_formats <- "measure_list"
    profile$ndim <- "1d"
    profile$n_channels <- 1L
    profile$n_samples <- length(ml)
    m_info <- .app_inspect_measure_list(ml, axis_spacing = axis_spacing)
    profile$axis_spacing <- m_info$axis_spacing
    profile$n_points_min <- m_info$n_points_min
    profile$has_missing_values <- m_info$has_missing_values
    profile$all_positive <- m_info$all_positive
    profile$min_value <- m_info$min_value
    return(profile)
  }

  # Case 6: data.frame / tibble
  if (is.data.frame(data)) {
    df_prof <- .app_inspect_data_frame(data, axis_spacing = axis_spacing)
    profile$data_formats <- df_prof$data_formats
    profile$ndim <- df_prof$ndim
    profile$axis_spacing <- axis_spacing %||% df_prof$axis_spacing
    if (is.na(profile$axis_domain)) {
      profile$axis_domain <- df_prof$axis_domain %||% NA_character_
    }
    profile$n_points_min <- df_prof$n_points_min
    profile$n_channels <- df_prof$n_channels
    profile$n_samples <- df_prof$n_samples
    profile$has_missing_values <- df_prof$has_missing_values
    profile$all_positive <- df_prof$all_positive
    profile$min_value <- df_prof$min_value
    profile$has_peaks <- df_prof$has_peaks
    if (!explicit_roles && length(df_prof$detected_roles) > 0L) {
      profile$present_roles <- unique(c(
        profile$present_roles,
        df_prof$detected_roles
      ))
    }
    return(profile)
  }

  cli::cli_abort(
    "{.arg data} must be a data frame, {.cls recipe}, {.cls measure_record}, {.cls measure_tbl}, {.cls measure_list}, {.cls measure_nd_tbl}, {.cls measure_nd_list}, or {.cls measure_acquisition}.",
    call = call
  )
}

.app_inspect_data_frame <- function(
  data,
  axis_spacing = NULL,
  id_cols = NULL
) {
  nd_cols <- find_measure_nd_cols(data)
  m_cols <- setdiff(find_measure_cols(data), nd_cols)
  p_cols <- find_peaks_cols(data)
  detected_roles <- .app_detect_column_roles(data, include_outcome = TRUE)
  scalar_feats <- .app_scalar_feature_cols(data, id_cols = id_cols)

  out <- list(
    data_formats = character(),
    ndim = NA_character_,
    axis_spacing = axis_spacing %||% NA_character_,
    axis_domain = NA_character_,
    n_points_min = NA_integer_,
    n_channels = 0L,
    n_samples = nrow(data),
    has_missing_values = NA,
    all_positive = NA,
    min_value = NA_real_,
    has_peaks = length(p_cols) > 0L,
    has_scalar_features = length(scalar_feats) > 0L,
    detected_roles = detected_roles
  )

  # Already contains nD measure column(s) — aggregate across ALL nd_cols
  if (length(nd_cols) > 0L) {
    fmts <- "measure_nd_list"
    if (length(m_cols) > 0L) {
      fmts <- c(fmts, "measure_list")
    }
    if (length(scalar_feats) > 0L) {
      fmts <- c(fmts, "tabular_features")
    }
    out$data_formats <- fmts
    out$ndim <- if (length(m_cols) == 0L) "nd" else NA_character_
    out$n_channels <- length(nd_cols) + length(m_cols)

    nd_infos <- lapply(nd_cols, function(col) .app_inspect_nd_list(data[[col]]))
    m_infos <- lapply(
      m_cols,
      function(col) {
        .app_inspect_measure_list(data[[col]], axis_spacing = axis_spacing)
      }
    )
    all_infos <- c(nd_infos, m_infos)
    pts_vals <- vapply(all_infos, function(x) x$n_points_min, integer(1))
    pts_vals <- pts_vals[!is.na(pts_vals)]
    out$n_points_min <- if (length(pts_vals) > 0L) {
      as.integer(min(pts_vals))
    } else {
      NA_integer_
    }
    out$has_missing_values <- .app_combine_bool_any_true(vapply(
      all_infos,
      function(x) x$has_missing_values,
      logical(1)
    ))
    out$all_positive <- .app_combine_bool_all_true(vapply(
      all_infos,
      function(x) x$all_positive,
      logical(1)
    ))
    out$min_value <- .app_combine_min_value(vapply(
      all_infos,
      function(x) x$min_value,
      numeric(1)
    ))
    if (length(m_infos) > 0L && length(nd_infos) == 0L) {
      out$axis_spacing <- .app_combine_spacing(vapply(
        m_infos,
        function(x) x$axis_spacing,
        character(1)
      ))
    }
    return(out)
  }

  # Already contains 1D measure_list column(s) — aggregate across ALL m_cols
  if (length(m_cols) > 0L) {
    out$data_formats <- if (length(scalar_feats) > 0L) {
      c("measure_list", "tabular_features")
    } else {
      "measure_list"
    }
    out$ndim <- "1d"
    out$n_channels <- length(m_cols)
    for (col in m_cols) {
      col_dom <- .app_axis_domain_from_attr(data[[col]])
      if (!is.na(col_dom)) {
        out$axis_domain <- col_dom
        break
      }
    }
    m_infos <- lapply(
      m_cols,
      function(col) {
        .app_inspect_measure_list(data[[col]], axis_spacing = axis_spacing)
      }
    )
    out$axis_spacing <- .app_combine_spacing(vapply(
      m_infos,
      function(x) x$axis_spacing,
      character(1)
    ))
    pts_vals <- vapply(m_infos, function(x) x$n_points_min, integer(1))
    pts_vals <- pts_vals[!is.na(pts_vals)]
    out$n_points_min <- if (length(pts_vals) > 0L) {
      as.integer(min(pts_vals))
    } else {
      NA_integer_
    }
    out$has_missing_values <- .app_combine_bool_any_true(vapply(
      m_infos,
      function(x) x$has_missing_values,
      logical(1)
    ))
    out$all_positive <- .app_combine_bool_all_true(vapply(
      m_infos,
      function(x) x$all_positive,
      logical(1)
    ))
    out$min_value <- .app_combine_min_value(vapply(
      m_infos,
      function(x) x$min_value,
      numeric(1)
    ))
    return(out)
  }

  # Raw tabular: reuse measure_identify_columns() to distinguish wide vs long vs features
  col_info <- measure_identify_columns(data)
  spectral_cols <- col_info$column[col_info$type != "other"]

  long_loc_hints <- c(
    "location",
    "wavenumber",
    "wavelength",
    "rt",
    "retention_time",
    "time",
    "mz",
    "ppm",
    "channel"
  )
  long_val_hints <- c(
    "value",
    "signal",
    "intensity",
    "absorbance",
    "transmittance",
    "response"
  )
  lower_names <- tolower(names(data))
  has_long_loc <- any(lower_names %in% long_loc_hints)
  has_long_val <- any(lower_names %in% long_val_hints)

  if (length(spectral_cols) >= 2L) {
    out$axis_domain <- .app_classify_axis_domain(
      col_types = col_info$type[col_info$type != "other"]
    )
    extra_feats <- setdiff(scalar_feats, spectral_cols)
    out$data_formats <- if (length(extra_feats) > 0L) {
      c("tabular_wide", "tabular_features")
    } else {
      "tabular_wide"
    }
    out$ndim <- "1d"
    out$n_channels <- 1L
    out$n_points_min <- length(spectral_cols)
    mat <- as.matrix(data[, spectral_cols, drop = FALSE])
    out$has_missing_values <- anyNA(mat)
    finite_vals <- mat[!is.na(mat)]
    out$all_positive <- length(finite_vals) > 0L && all(finite_vals > 0)
    out$min_value <- .app_safe_min(finite_vals)
  } else if (has_long_loc && has_long_val) {
    loc_hits <- names(data)[lower_names %in% long_loc_hints]
    out$axis_domain <- .app_classify_axis_domain(axis_names = loc_hits)
    out$data_formats <- "tabular_long"
    out$ndim <- "1d"
    out$n_channels <- 1L
    out$has_scalar_features <- FALSE
    # Only compute long-format n_samples from explicit ID/grouping declarations;
    # otherwise leave undetermined rather than treating rows as samples.
    g_stats <- .app_long_group_stats(data, id_cols)
    out$n_samples <- g_stats$n_samples
    out$n_points_min <- g_stats$n_points_min
    val_col <- names(data)[match(TRUE, lower_names %in% long_val_hints)]
    if (!is.na(val_col) && is.numeric(data[[val_col]])) {
      v <- data[[val_col]]
      out$has_missing_values <- anyNA(v)
      fv <- v[!is.na(v)]
      out$all_positive <- length(fv) > 0L && all(fv > 0)
      out$min_value <- .app_safe_min(fv)
    }
  } else if (length(scalar_feats) > 0L) {
    out$data_formats <- "tabular_features"
    out$ndim <- "1d"
    out$n_channels <- NA_integer_
    mat <- as.matrix(data[, scalar_feats, drop = FALSE])
    out$has_missing_values <- anyNA(mat)
    fv <- mat[!is.na(mat)]
    out$all_positive <- length(fv) > 0L && all(fv > 0)
    out$min_value <- .app_safe_min(fv)
  } else {
    num_cols <- names(data)[vapply(data, is.numeric, logical(1))]
    if (length(num_cols) >= 3L) {
      out$data_formats <- c("tabular_wide", "tabular_long", "tabular_features")
    } else {
      out$data_formats <- "tabular_long"
      out$n_samples <- NA_integer_
    }
    out$ndim <- "1d"
    out$n_channels <- 1L
  }
  out
}

.app_inspect_measure_list <- function(ml, axis_spacing = NULL) {
  out <- list(
    axis_spacing = axis_spacing %||% NA_character_,
    n_points_min = NA_integer_,
    has_missing_values = NA,
    all_positive = NA,
    min_value = NA_real_
  )
  if (length(ml) == 0L) {
    return(out)
  }
  out$n_points_min <- min(vapply(ml, nrow, integer(1)))
  out$has_missing_values <- any(vapply(
    ml,
    function(m) anyNA(m$value),
    logical(1)
  ))
  out$all_positive <- all(vapply(
    ml,
    function(m) {
      v <- m$value[!is.na(m$value)]
      length(v) > 0L && all(v > 0)
    },
    logical(1)
  ))
  out$min_value <- .app_combine_min_value(vapply(
    ml,
    function(m) .app_safe_min(m$value),
    numeric(1)
  ))
  if (is.null(axis_spacing)) {
    # Reuse measure_axis_info() across members
    regular_flags <- vapply(
      ml,
      function(m) {
        if (nrow(m) < 2L) {
          return(NA)
        }
        info <- tryCatch(measure_axis_info(m), error = function(e) NULL)
        if (is.null(info) || is.null(info$regular) || is.na(info$regular)) {
          return(NA)
        }
        isTRUE(info$regular)
      },
      logical(1)
    )
    if (!anyNA(regular_flags)) {
      out$axis_spacing <- if (all(regular_flags)) "regular" else "irregular"
    }
  }
  out
}

.app_detect_column_roles <- function(data, include_outcome = TRUE) {
  roles <- character()
  lower_names <- tolower(names(data))

  if ("sample_type" %in% lower_names) {
    col <- data[[match("sample_type", lower_names)]]
    vals <- tolower(as.character(stats::na.omit(col)))
    if (any(vals %in% c("blank", "solvent_blank", "method_blank"))) {
      roles <- c(roles, "blank")
    }
    if (any(vals %in% c("qc", "quality_control", "control"))) {
      roles <- c(roles, "qc")
    }
    if (any(vals %in% c("standard", "cal", "calibrant", "calibration"))) {
      roles <- c(roles, "standard")
    }
    if (any(vals %in% c("reference", "ref"))) {
      roles <- c(roles, "reference")
    }
  }
  if (any(lower_names %in% c("run_order", "injection_order", "order"))) {
    roles <- c(roles, "run_order")
  }
  if (any(lower_names %in% c("batch", "batch_id"))) {
    roles <- c(roles, "batch")
  }
  if (any(lower_names %in% c("dilution", "dilution_factor"))) {
    roles <- c(roles, "dilution")
  }
  if (
    any(lower_names %in% c("surrogate", "surrogate_conc", "expected_surrogate"))
  ) {
    roles <- c(roles, "surrogate")
  }
  if (
    isTRUE(include_outcome) &&
      any(lower_names %in% c("outcome", "y", "target", "concentration", "conc"))
  ) {
    roles <- c(roles, "outcome")
  }
  unique(roles)
}

.app_eval_roles <- function(required_roles, profile) {
  if (length(required_roles) == 0L) {
    return(list(
      status = "applicable",
      reason = "All required context roles are present."
    ))
  }
  missing_roles <- setdiff(required_roles, profile$present_roles)
  if (length(missing_roles) == 0L) {
    return(list(
      status = "applicable",
      reason = "All required context roles are present."
    ))
  }
  definitely_absent <- if (isTRUE(profile$roles_complete)) {
    missing_roles
  } else {
    intersect(missing_roles, profile$known_absent_roles %||% character())
  }
  if (length(definitely_absent) > 0L) {
    return(list(
      status = "not_applicable",
      reason = paste0(
        "Requires declared context role(s) [",
        paste(definitely_absent, collapse = ", "),
        "], which are absent from this dataset."
      )
    ))
  }
  list(
    status = "cannot_be_determined",
    reason = paste0(
      "Requires context role(s) [",
      paste(missing_roles, collapse = ", "),
      "], which were not declared on this dataset."
    )
  )
}

.app_eval_step <- function(
  step_name,
  category,
  decl,
  profile,
  check_packages = TRUE
) {
  if (is.null(decl)) {
    return(list(
      status = "cannot_be_determined",
      reason = "Step was registered without applicability metadata.",
      deciding_declaration = "applicability"
    ))
  }

  inp <- decl$input_structure
  ctx <- decl$required_context
  pre <- decl$preconditions

  state <- new.env(parent = emptyenv())
  state$undetermined <- NULL
  mark_undetermined <- function(reason, deciding_declaration) {
    if (is.null(state$undetermined)) {
      state$undetermined <- list(
        reason = reason,
        deciding_declaration = deciding_declaration
      )
    }
    invisible(NULL)
  }

  # 1. Existing recipe conflicts (e.g., already has output step or conflicting step/category)
  if (
    isTRUE(profile$has_output_step) &&
      !identical(category, "io") &&
      !any(
        c("tabular_wide", "tabular_long", "tabular_features") %in%
          inp$data_format
      )
  ) {
    return(list(
      status = "not_applicable",
      reason = "Recipe already contains an output step; processing steps must precede output.",
      deciding_declaration = "preconditions.conflicts_with"
    ))
  }
  if (length(pre$conflicts_with) > 0L) {
    hit_steps <- intersect(pre$conflicts_with, profile$existing_steps)
    hit_cats <- intersect(pre$conflicts_with, profile$existing_categories)
    if (length(hit_steps) > 0L || length(hit_cats) > 0L) {
      return(list(
        status = "not_applicable",
        reason = paste0(
          "Conflicts with existing recipe step/category [",
          paste(c(hit_steps, hit_cats), collapse = ", "),
          "]."
        ),
        deciding_declaration = "preconditions.conflicts_with"
      ))
    }
  }

  # 2. Data format compatibility
  if (length(profile$data_formats) == 0L) {
    mark_undetermined(
      "Input data format could not be determined.",
      "input_structure.data_format"
    )
  } else if (!any(profile$data_formats %in% inp$data_format)) {
    return(list(
      status = "not_applicable",
      reason = paste0(
        "Step requires data_format in [",
        paste(inp$data_format, collapse = ", "),
        "], but input has [",
        paste(profile$data_formats, collapse = ", "),
        "]."
      ),
      deciding_declaration = "input_structure.data_format"
    ))
  }

  # 3. Dimensionality compatibility
  if (is.na(profile$ndim)) {
    if (length(inp$ndim) < length(.applicability_ndims)) {
      mark_undetermined(
        paste0(
          "Step requires dimensionality in [",
          paste(inp$ndim, collapse = ", "),
          "], which cannot be determined from this input."
        ),
        "input_structure.ndim"
      )
    }
  } else if (!(profile$ndim %in% inp$ndim)) {
    return(list(
      status = "not_applicable",
      reason = paste0(
        "Step requires dimensionality in [",
        paste(inp$ndim, collapse = ", "),
        "], but input is ",
        profile$ndim,
        "."
      ),
      deciding_declaration = "input_structure.ndim"
    ))
  }

  # 3b. Excluded physical axis domains (e.g., no time warping on FT frequency axes)
  excl_domains <- inp$excluded_axis_domains %||% character()
  if (
    length(excl_domains) > 0L &&
      !is.na(profile$axis_domain) &&
      profile$axis_domain %in% excl_domains
  ) {
    reason <- if (identical(profile$axis_domain, "ft_frequency")) {
      paste0(
        "Step is not applicable to Fourier-transform frequency-domain axes ",
        "(ppm, Hz, cm^-1): nonlinear warping distorts J-couplings, Lorentzian ",
        "lineshapes, and quantitative integrals. Use rigid chemical-shift ",
        "referencing (measure_reference_nmr() or step_measure_align_shift()) instead."
      )
    } else {
      paste0(
        "Step excludes axis_domain '",
        profile$axis_domain,
        "'."
      )
    }
    return(list(
      status = "not_applicable",
      reason = reason,
      deciding_declaration = "input_structure.excluded_axis_domains"
    ))
  }

  # 4. Required internal columns (e.g., peaks or .peaks)
  if (any(c("peaks", ".peaks") %in% ctx$required_columns)) {
    if (identical(profile$has_peaks, FALSE)) {
      return(list(
        status = "not_applicable",
        reason = "Step requires a detected peaks column (run peak detection first).",
        deciding_declaration = "required_context.required_columns"
      ))
    }
    if (is.na(profile$has_peaks)) {
      mark_undetermined(
        "Step requires a detected peaks column, whose presence cannot be determined.",
        "required_context.required_columns"
      )
    }
  }

  # 5. Minimum channels
  if (inp$min_channels > 1L && is.na(profile$n_channels)) {
    mark_undetermined(
      paste0(
        "Step requires at least ",
        inp$min_channels,
        " measurement channels, which cannot be determined from this input."
      ),
      "input_structure.min_channels"
    )
  } else if (
    !is.na(profile$n_channels) &&
      profile$n_channels < inp$min_channels
  ) {
    return(list(
      status = "not_applicable",
      reason = paste0(
        "Step requires at least ",
        inp$min_channels,
        " measurement channels, but input has ",
        profile$n_channels,
        "."
      ),
      deciding_declaration = "input_structure.min_channels"
    ))
  }

  # 6. Minimum samples
  if (inp$min_samples > 1L && is.na(profile$n_samples)) {
    mark_undetermined(
      paste0(
        "Step requires at least ",
        inp$min_samples,
        " samples, which cannot be determined without declared sample grouping."
      ),
      "input_structure.min_samples"
    )
  } else if (
    !is.na(profile$n_samples) &&
      profile$n_samples < inp$min_samples
  ) {
    return(list(
      status = "not_applicable",
      reason = paste0(
        "Step requires at least ",
        inp$min_samples,
        " samples, but input has ",
        profile$n_samples,
        "."
      ),
      deciding_declaration = "input_structure.min_samples"
    ))
  }

  # 7. Minimum points
  if (inp$min_points > 1L && is.na(profile$n_points_min)) {
    mark_undetermined(
      paste0(
        "Step requires at least ",
        inp$min_points,
        " points per measurement, which cannot be determined from this input."
      ),
      "input_structure.min_points"
    )
  } else if (
    !is.na(profile$n_points_min) &&
      profile$n_points_min < inp$min_points
  ) {
    return(list(
      status = "not_applicable",
      reason = paste0(
        "Step requires at least ",
        inp$min_points,
        " points per measurement, but input has ",
        profile$n_points_min,
        "."
      ),
      deciding_declaration = "input_structure.min_points"
    ))
  }

  # 8. Missing values constraint
  if (isFALSE(inp$allow_missing_values)) {
    if (isTRUE(profile$has_missing_values)) {
      return(list(
        status = "not_applicable",
        reason = "Step does not allow missing values (impute missing values first).",
        deciding_declaration = "input_structure.allow_missing_values"
      ))
    }
    if (is.na(profile$has_missing_values)) {
      mark_undetermined(
        "Step does not allow missing values, which could not be verified for this input.",
        "input_structure.allow_missing_values"
      )
    }
  }

  # 9. Value domain constraint
  if (inp$value_domain %in% c("positive", "transmittance")) {
    if (isFALSE(profile$all_positive)) {
      return(list(
        status = "not_applicable",
        reason = paste0(
          "Step requires strictly positive values (value_domain = '",
          inp$value_domain,
          "'), but input contains zero or negative values."
        ),
        deciding_declaration = "input_structure.value_domain"
      ))
    }
    if (is.na(profile$all_positive)) {
      mark_undetermined(
        paste0(
          "Step requires strictly positive values (value_domain = '",
          inp$value_domain,
          "'), which could not be verified for this input."
        ),
        "input_structure.value_domain"
      )
    }
  }

  # 10. Optional package availability
  if (isTRUE(check_packages) && length(ctx$optional_packages) > 0L) {
    missing_pkgs <- ctx$optional_packages[
      !vapply(
        ctx$optional_packages,
        rlang::is_installed,
        logical(1)
      )
    ]
    if (length(missing_pkgs) > 0L) {
      return(list(
        status = "not_applicable",
        reason = paste0(
          "Requires optional package(s) not installed: [",
          paste(missing_pkgs, collapse = ", "),
          "]."
        ),
        deciding_declaration = "required_context.optional_packages"
      ))
    }
  }

  # 11. Axis spacing (definite exclusion vs undetermined — check before returning undetermined)
  if (identical(inp$axis_spacing, "regular")) {
    if (identical(profile$axis_spacing, "irregular")) {
      return(list(
        status = "not_applicable",
        reason = "Step requires an evenly spaced axis, but input axis spacing is irregular.",
        deciding_declaration = "input_structure.axis_spacing"
      ))
    }
    if (is.na(profile$axis_spacing)) {
      mark_undetermined(
        "Step requires an evenly spaced axis, which cannot be determined from this input without axis_spacing.",
        "input_structure.axis_spacing"
      )
    }
  }

  # 12. Prerequisite categories (preconditions$requires_before)
  if (length(pre$requires_before) > 0L) {
    is_ingested <- any(
      c("measure_list", "measure_nd_list", "acquisition") %in%
        profile$data_formats
    )
    for (req_cat in pre$requires_before) {
      if (identical(req_cat, "io")) {
        if (!("io" %in% profile$existing_categories || is_ingested)) {
          if (
            isTRUE(profile$history_known) || length(profile$data_formats) > 0L
          ) {
            return(list(
              status = "not_applicable",
              reason = "Step requires measurement ingestion ('io') before running.",
              deciding_declaration = "preconditions.requires_before"
            ))
          }
          mark_undetermined(
            "Step requires measurement ingestion ('io') before running.",
            "preconditions.requires_before"
          )
        }
      } else if (identical(req_cat, "peaks")) {
        if (
          !(req_cat %in%
            profile$existing_categories ||
            isTRUE(profile$has_peaks))
        ) {
          if (
            isTRUE(profile$history_known) || identical(profile$has_peaks, FALSE)
          ) {
            return(list(
              status = "not_applicable",
              reason = "Step requires preceding 'peaks' step before running.",
              deciding_declaration = "preconditions.requires_before"
            ))
          }
          mark_undetermined(
            "Step requires preceding 'peaks' step, which cannot be determined without recipe history.",
            "preconditions.requires_before"
          )
        }
      } else if (!(req_cat %in% profile$existing_categories)) {
        if (isTRUE(profile$history_known)) {
          return(list(
            status = "not_applicable",
            reason = paste0(
              "Step requires preceding '",
              req_cat,
              "' step in recipe before running."
            ),
            deciding_declaration = "preconditions.requires_before"
          ))
        }
        mark_undetermined(
          paste0(
            "Step requires preceding '",
            req_cat,
            "' step, which cannot be determined without recipe history."
          ),
          "preconditions.requires_before"
        )
      }
    }
  }

  # 13. Required context roles (definite exclusion vs undetermined)
  if (length(ctx$required_roles) > 0L) {
    role_eval <- .app_eval_roles(ctx$required_roles, profile)
    if (identical(role_eval$status, "not_applicable")) {
      return(list(
        status = "not_applicable",
        reason = role_eval$reason,
        deciding_declaration = "required_context.required_roles"
      ))
    }
    if (identical(role_eval$status, "cannot_be_determined")) {
      mark_undetermined(role_eval$reason, "required_context.required_roles")
    }
  }

  if (!is.null(state$undetermined)) {
    return(list(
      status = "cannot_be_determined",
      reason = state$undetermined$reason,
      deciding_declaration = state$undetermined$deciding_declaration
    ))
  }

  list(
    status = "applicable",
    reason = "All declared structural and context requirements are satisfied.",
    deciding_declaration = "all_declared_requirements_met"
  )
}

.app_eval_step_instance <- function(
  step_obj,
  step_name,
  prefix_rec,
  check_packages = TRUE
) {
  steps <- measure_steps(include_applicability = TRUE)
  idx <- match(step_name, steps$step_name)
  if (is.na(idx)) {
    return(NULL)
  }
  decl <- steps$applicability[[idx]]
  cat <- steps$category[[idx]]
  if (is.null(decl)) {
    return(NULL)
  }
  profile <- .app_inspect_data(prefix_rec)

  # Adjust declaration/profile for step-instance configured arguments
  if (
    identical(step_name, "step_measure_input_wide") &&
      is.data.frame(prefix_rec$template)
  ) {
    sel <- .app_eval_recipe_selector(
      step_obj$terms,
      prefix_rec$template,
      prefix_rec$var_info
    )
    if (
      length(sel) > 0L &&
        all(sel %in% names(prefix_rec$template)) &&
        all(vapply(prefix_rec$template[sel], is.numeric, logical(1)))
    ) {
      profile$data_formats <- unique(c(profile$data_formats, "tabular_wide"))
      if (is.na(profile$ndim)) {
        profile$ndim <- "1d"
      }
      if (is.na(profile$n_points_min)) {
        mat <- as.matrix(prefix_rec$template[, sel, drop = FALSE])
        profile$n_points_min <- length(sel)
        profile$has_missing_values <- anyNA(mat)
        fv <- mat[!is.na(mat)]
        profile$all_positive <- length(fv) > 0L && all(fv > 0)
        profile$min_value <- .app_safe_min(fv)
      }
    }
  }

  if (
    identical(step_name, "step_measure_input_long") &&
      is.data.frame(prefix_rec$template)
  ) {
    val_sel <- .app_eval_recipe_selector(
      step_obj$terms,
      prefix_rec$template,
      prefix_rec$var_info
    )
    loc_sel <- if (!is.null(step_obj$location)) {
      .app_eval_recipe_selector(
        step_obj$location,
        prefix_rec$template,
        prefix_rec$var_info
      )
    } else {
      character()
    }
    if (
      length(val_sel) > 0L &&
        all(val_sel %in% names(prefix_rec$template)) &&
        all(vapply(prefix_rec$template[val_sel], is.numeric, logical(1))) &&
        (is.null(step_obj$location) || length(loc_sel) > 0L)
    ) {
      profile$data_formats <- unique(c(profile$data_formats, "tabular_long"))
      if (is.na(profile$ndim)) {
        profile$ndim <- "1d"
      }
    }
  }

  if (identical(step_name, "step_measure_subtract_blank")) {
    if (!is.null(step_obj$blank)) {
      decl$required_context$required_roles <- setdiff(
        decl$required_context$required_roles,
        "blank"
      )
    } else if (
      !is.null(step_obj$blank_col) &&
        !is.null(step_obj$blank_value) &&
        is.data.frame(prefix_rec$template) &&
        step_obj$blank_col %in% names(prefix_rec$template) &&
        any(prefix_rec$template[[step_obj$blank_col]] %in% step_obj$blank_value)
    ) {
      profile$present_roles <- unique(c(profile$present_roles, "blank"))
    }
  }

  if (
    step_name %in%
      c("step_measure_subtract_reference", "step_measure_ratio_reference") &&
      !is.null(step_obj$reference)
  ) {
    decl$required_context$required_roles <- setdiff(
      decl$required_context$required_roles,
      "reference"
    )
  }

  if (identical(step_name, "step_measure_log")) {
    off <- step_obj$offset
    if (is.numeric(off) && length(off) == 1L && is.finite(off) && off > 0) {
      if (!is.na(profile$min_value)) {
        profile$all_positive <- (profile$min_value + off) > 0
      } else {
        profile$all_positive <- NA
      }
    }
  }

  .app_eval_step(
    step_name = step_name,
    category = cat,
    decl = decl,
    profile = profile,
    check_packages = check_packages
  )
}
