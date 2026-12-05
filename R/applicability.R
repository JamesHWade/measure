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
  "measure_list",
  "measure_nd_list",
  "acquisition"
)

.applicability_ndims <- c("1d", "nd")
.applicability_axis_spacings <- c("any", "regular")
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
.applicability_columns <- c("peaks")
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
#'   subset of `"tabular_wide"`, `"tabular_long"`, `"measure_list"`,
#'   `"measure_nd_list"`, `"acquisition"`.
#' @param ndim Character vector of supported measurement dimensionalities:
#'   subset of `c("1d", "nd")`.
#' @param axis_spacing Required coordinate spacing: `"any"` or `"regular"`.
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
#'   (currently subset of `"peaks"`).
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
#'   `"tabular_wide"`, `"tabular_long"`, `"measure_list"`, `"measure_nd_list"`,
#'   `"acquisition"`.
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
  check_packages = TRUE
) {
  call <- rlang::current_env()
  profile <- .app_inspect_data(
    data = data,
    roles = roles,
    axis_spacing = axis_spacing,
    call = call
  )
  packs <- measure_packs(include_applicability = TRUE)
  all_steps <- measure_applicable_steps(
    data = data,
    roles = roles,
    axis_spacing = axis_spacing,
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
      reasons[[i]] <- role_eval$reason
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

.app_inspect_data <- function(
  data,
  roles = NULL,
  axis_spacing = NULL,
  call = rlang::caller_env()
) {
  profile <- list(
    data_formats = character(),
    ndim = NA_character_,
    axis_spacing = axis_spacing %||% NA_character_,
    n_points_min = NA_integer_,
    n_channels = NA_integer_,
    n_samples = NA_integer_,
    has_missing_values = NA,
    all_positive = NA,
    has_peaks = FALSE,
    roles_known = !is.null(roles),
    present_roles = roles %||% character(),
    existing_steps = character(),
    existing_categories = character(),
    has_output_step = FALSE
  )

  # Case 1: recipes::recipe object
  if (inherits(data, "recipe")) {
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

    # Determine categories already present
    reg <- .measure_registry$steps
    profile$existing_categories <- unique(stats::na.omit(
      reg$category[match(step_classes, reg$step_name)]
    ))
    has_input <- any(
      step_classes %in% c("step_measure_input_wide", "step_measure_input_long")
    )
    has_output <- any(
      step_classes %in%
        c("step_measure_output_wide", "step_measure_output_long")
    )
    profile$has_output_step <- has_output

    # Extract roles declared in recipe var_info + template data
    recipe_roles <- character()
    if (is.data.frame(var_info) && "role" %in% names(var_info)) {
      r_vals <- unique(stats::na.omit(var_info$role))
      recipe_roles <- intersect(r_vals, .applicability_roles)
    }
    inferred_col_roles <- if (is.data.frame(data$template)) {
      .app_detect_column_roles(data$template)
    } else {
      character()
    }
    profile$roles_known <- TRUE
    profile$present_roles <- unique(c(
      profile$present_roles,
      recipe_roles,
      inferred_col_roles
    ))

    if (is.data.frame(data$template)) {
      base_prof <- .app_inspect_data_frame(
        data$template,
        axis_spacing = axis_spacing
      )
      profile$n_samples <- base_prof$n_samples
      profile$n_points_min <- base_prof$n_points_min
      profile$has_missing_values <- base_prof$has_missing_values
      profile$all_positive <- base_prof$all_positive
      profile$axis_spacing <- axis_spacing %||% base_prof$axis_spacing
      profile$has_peaks <- base_prof$has_peaks ||
        ("step_measure_peaks_detect" %in% step_classes)

      if (has_input && !has_output) {
        # After an input step, data becomes measure_list (or measure_nd_list)
        input_step <- data$steps[[which(
          step_classes %in%
            c("step_measure_input_wide", "step_measure_input_long")
        )[[1L]]]]
        is_nd_input <- inherits(input_step, "step_measure_input_long") &&
          !is.null(input_step$location) &&
          length(input_step$location) > 1L
        profile$data_formats <- if (is_nd_input) {
          "measure_nd_list"
        } else {
          "measure_list"
        }
        profile$ndim <- if (is_nd_input) "nd" else "1d"
        profile$n_channels <- max(1L, base_prof$n_channels, na.rm = TRUE)
      } else {
        profile$data_formats <- base_prof$data_formats
        profile$ndim <- base_prof$ndim
        profile$n_channels <- base_prof$n_channels
      }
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
      m_info <- .app_inspect_measure_list(
        data$curves$.measures,
        axis_spacing = axis_spacing
      )
      profile$axis_spacing <- m_info$axis_spacing
      profile$n_points_min <- m_info$n_points_min
      profile$has_missing_values <- m_info$has_missing_values
      profile$all_positive <- m_info$all_positive
    }
    # Check if sample_role annotations are attached (#231 integration!)
    ann <- measure_annotations(data)
    if (nrow(ann) > 0L && any(ann$element == "sample_role")) {
      role_map <- measure_role_vocabulary_map()
      ann_roles <- ann[ann$element == "sample_role", , drop = FALSE]
      matched <- role_map$role[match(ann_roles$term_id, role_map$term_id)]
      matched <- intersect(stats::na.omit(matched), .applicability_roles)
      if (length(matched) > 0L) {
        profile$present_roles <- unique(c(profile$present_roles, matched))
        profile$roles_known <- TRUE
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
    } else {
      profile$n_samples <- length(data)
      if (length(data) > 0L) {
        profile$n_points_min <- min(vapply(data, nrow, integer(1)))
        profile$has_missing_values <- any(vapply(
          data,
          function(m) anyNA(m$value),
          logical(1)
        ))
        profile$all_positive <- all(vapply(
          data,
          function(m) {
            v <- m$value[!is.na(m$value)]
            length(v) > 0L && all(v > 0)
          },
          logical(1)
        ))
      }
    }
    return(profile)
  }

  # Case 5: standalone measure_tbl or measure_list
  if (is_measure_tbl(data) || is_measure_list(data)) {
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
    return(profile)
  }

  # Case 6: data.frame / tibble
  if (is.data.frame(data)) {
    df_prof <- .app_inspect_data_frame(data, axis_spacing = axis_spacing)
    profile$data_formats <- df_prof$data_formats
    profile$ndim <- df_prof$ndim
    profile$axis_spacing <- axis_spacing %||% df_prof$axis_spacing
    profile$n_points_min <- df_prof$n_points_min
    profile$n_channels <- df_prof$n_channels
    profile$n_samples <- df_prof$n_samples
    profile$has_missing_values <- df_prof$has_missing_values
    profile$all_positive <- df_prof$all_positive
    profile$has_peaks <- df_prof$has_peaks
    if (length(df_prof$detected_roles) > 0L) {
      profile$present_roles <- unique(c(
        profile$present_roles,
        df_prof$detected_roles
      ))
      profile$roles_known <- TRUE
    }
    return(profile)
  }

  cli::cli_abort(
    "{.arg data} must be a data frame, {.cls recipe}, {.cls measure_record}, {.cls measure_tbl}, {.cls measure_list}, {.cls measure_nd_tbl}, {.cls measure_nd_list}, or {.cls measure_acquisition}.",
    call = call
  )
}

.app_inspect_data_frame <- function(data, axis_spacing = NULL) {
  m_cols <- find_measure_cols(data)
  nd_cols <- find_measure_nd_cols(data)
  p_cols <- find_peaks_cols(data)
  detected_roles <- .app_detect_column_roles(data)

  out <- list(
    data_formats = character(),
    ndim = NA_character_,
    axis_spacing = axis_spacing %||% NA_character_,
    n_points_min = NA_integer_,
    n_channels = 0L,
    n_samples = nrow(data),
    has_missing_values = NA,
    all_positive = NA,
    has_peaks = length(p_cols) > 0L,
    detected_roles = detected_roles
  )

  # Already contains nD measure columns
  if (length(nd_cols) > 0L) {
    out$data_formats <- "measure_nd_list"
    out$ndim <- "nd"
    out$n_channels <- length(nd_cols)
    first_col <- data[[nd_cols[[1L]]]]
    if (length(first_col) > 0L) {
      out$n_points_min <- min(vapply(first_col, nrow, integer(1)))
      out$has_missing_values <- any(vapply(
        first_col,
        function(m) anyNA(m$value),
        logical(1)
      ))
      out$all_positive <- all(vapply(
        first_col,
        function(m) {
          v <- m$value[!is.na(m$value)]
          length(v) > 0L && all(v > 0)
        },
        logical(1)
      ))
    }
    return(out)
  }

  # Already contains 1D measure_list column(s)
  if (length(m_cols) > 0L) {
    out$data_formats <- "measure_list"
    out$ndim <- "1d"
    out$n_channels <- length(m_cols)
    m_info <- .app_inspect_measure_list(
      data[[m_cols[[1L]]]],
      axis_spacing = axis_spacing
    )
    out$axis_spacing <- m_info$axis_spacing
    out$n_points_min <- m_info$n_points_min
    out$has_missing_values <- m_info$has_missing_values
    out$all_positive <- m_info$all_positive
    return(out)
  }

  # Raw tabular: reuse measure_identify_columns() to distinguish wide vs long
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
    out$data_formats <- "tabular_wide"
    out$ndim <- "1d"
    out$n_channels <- 1L
    out$n_points_min <- length(spectral_cols)
    mat <- as.matrix(data[, spectral_cols, drop = FALSE])
    out$has_missing_values <- anyNA(mat)
    finite_vals <- mat[!is.na(mat)]
    out$all_positive <- length(finite_vals) > 0L && all(finite_vals > 0)
  } else if (has_long_loc && has_long_val) {
    out$data_formats <- "tabular_long"
    out$ndim <- "1d"
    out$n_channels <- 1L
    # Estimate sample count from ID column if present
    id_cols <- col_info$column[col_info$suggested_role == "id"]
    if (length(id_cols) > 0L) {
      out$n_samples <- length(unique(data[[id_cols[[1L]]]]))
    }
    val_col <- names(data)[match(TRUE, lower_names %in% long_val_hints)]
    if (!is.na(val_col) && is.numeric(data[[val_col]])) {
      v <- data[[val_col]]
      out$has_missing_values <- anyNA(v)
      fv <- v[!is.na(v)]
      out$all_positive <- length(fv) > 0L && all(fv > 0)
    }
  } else {
    # Ambiguous plain numeric table: could be wide or long depending on mapping
    num_cols <- names(data)[vapply(data, is.numeric, logical(1))]
    if (length(num_cols) >= 3L) {
      out$data_formats <- c("tabular_wide", "tabular_long")
      out$ndim <- "1d"
      out$n_channels <- 1L
    } else {
      out$data_formats <- "tabular_long"
      out$ndim <- "1d"
      out$n_channels <- 1L
    }
  }
  out
}

.app_inspect_measure_list <- function(ml, axis_spacing = NULL) {
  out <- list(
    axis_spacing = axis_spacing %||% NA_character_,
    n_points_min = NA_integer_,
    has_missing_values = NA,
    all_positive = NA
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

.app_detect_column_roles <- function(data) {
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
    any(lower_names %in% c("outcome", "y", "target", "concentration", "conc"))
  ) {
    roles <- c(roles, "outcome")
  }
  unique(roles)
}

.app_eval_roles <- function(required_roles, profile) {
  if (length(required_roles) == 0L) {
    return(list(status = "applicable", reason = NULL))
  }
  missing_roles <- setdiff(required_roles, profile$present_roles)
  if (length(missing_roles) == 0L) {
    return(list(status = "applicable", reason = NULL))
  }
  if (isTRUE(profile$roles_known)) {
    return(list(
      status = "not_applicable",
      reason = paste0(
        "Requires declared context role(s) [",
        paste(missing_roles, collapse = ", "),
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

  # 1. Existing recipe conflicts (e.g., already has output step or conflicting input)
  if (isTRUE(profile$has_output_step) && !identical(category, "io")) {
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
  if (
    length(profile$data_formats) > 0L &&
      !any(profile$data_formats %in% inp$data_format)
  ) {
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
  if (!is.na(profile$ndim) && !(profile$ndim %in% inp$ndim)) {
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

  # 4. Required internal columns (e.g., peaks)
  if ("peaks" %in% ctx$required_columns && !isTRUE(profile$has_peaks)) {
    return(list(
      status = "not_applicable",
      reason = "Step requires a detected peaks column (run step_measure_peaks_detect() first).",
      deciding_declaration = "required_context.required_columns"
    ))
  }

  # 5. Minimum channels
  if (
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
  if (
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
  if (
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
  if (isFALSE(inp$allow_missing_values) && isTRUE(profile$has_missing_values)) {
    return(list(
      status = "not_applicable",
      reason = "Step does not allow missing values (impute missing values first).",
      deciding_declaration = "input_structure.allow_missing_values"
    ))
  }

  # 9. Value domain constraint
  if (
    inp$value_domain %in%
      c("positive", "transmittance") &&
      isFALSE(profile$all_positive)
  ) {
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

  # 11. Axis spacing (definitive exclusion vs cannot_be_determined)
  if (identical(inp$axis_spacing, "regular")) {
    if (identical(profile$axis_spacing, "irregular")) {
      return(list(
        status = "not_applicable",
        reason = "Step requires an evenly spaced axis, but input axis spacing is irregular.",
        deciding_declaration = "input_structure.axis_spacing"
      ))
    }
    if (is.na(profile$axis_spacing)) {
      return(list(
        status = "cannot_be_determined",
        reason = "Step requires an evenly spaced axis, which cannot be determined from this input without axis_spacing.",
        deciding_declaration = "input_structure.axis_spacing"
      ))
    }
  }

  # 12. Required context roles (definitive exclusion vs cannot_be_determined)
  if (length(ctx$required_roles) > 0L) {
    role_eval <- .app_eval_roles(ctx$required_roles, profile)
    if (!identical(role_eval$status, "applicable")) {
      return(list(
        status = role_eval$status,
        reason = role_eval$reason,
        deciding_declaration = "required_context.required_roles"
      ))
    }
  }

  list(
    status = "applicable",
    reason = "All declared structural and context requirements are satisfied.",
    deciding_declaration = "all_declared_requirements_met"
  )
}
