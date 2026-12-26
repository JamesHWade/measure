# ==============================================================================
# Technique Pack Registry
#
# Registration and discovery system for technique packs (external packages).
# The registry is process-local: measure initializes its core entries from
# `.onLoad()`, and extension packages add their entries from their own
# `.onLoad()`. It intentionally has no public deregistration operation; the
# metadata is rebuilt when measure's registry is initialized again.
# ==============================================================================

# Internal registry environment
.measure_registry <- new.env(parent = emptyenv())

#' Reset the measure registry
#'
#' Clears all registered packs and steps. Used internally by `.onLoad()` and
#' in tests.
#'
#' @return Invisible `NULL`.
#' @noRd
.measure_registry_reset <- function() {
  .measure_registry$packs <- list()
  .measure_registry$steps <- data.frame(
    step_name = character(),
    pack_name = character(),
    category = character(),
    description = character(),
    technique = character(),
    stringsAsFactors = FALSE
  )
  .measure_registry$step_applicability <- list()
  invisible(NULL)
}

#' Register Core Steps
#'
#' Registers all built-in measure steps with structured applicability metadata.
#' Called from `.onLoad()`.
#'
#' @return Invisible `NULL`.
#' @noRd
.register_core_steps <- function() {
  app <- measure_step_applicability
  std_1d <- function(
    effect,
    axis_spacing = "any",
    excluded_axis_domains = character(),
    min_points = 1L,
    min_channels = 1L,
    min_samples = 1L,
    allow_missing_values = TRUE,
    value_domain = "any",
    required_roles = character(),
    required_columns = character(),
    optional_packages = character(),
    requires_before = "io",
    conflicts_with = character(),
    maturity = "stable",
    data_format = "measure_list",
    ndim = "1d"
  ) {
    app(
      data_format = data_format,
      ndim = ndim,
      axis_spacing = axis_spacing,
      excluded_axis_domains = excluded_axis_domains,
      min_points = min_points,
      min_channels = min_channels,
      min_samples = min_samples,
      allow_missing_values = allow_missing_values,
      value_domain = value_domain,
      required_roles = required_roles,
      required_columns = required_columns,
      optional_packages = optional_packages,
      effect = effect,
      requires_before = requires_before,
      conflicts_with = conflicts_with,
      maturity = maturity
    )
  }

  # Format: list(step_name, category, description, applicability)
  core_steps <- list(
    # I/O steps
    list(
      "step_measure_input_long",
      "io",
      "Convert long data to measure format",
      app(
        data_format = "tabular_long",
        ndim = c("1d", "nd"),
        effect = "ingest_measure",
        conflicts_with = "step_measure_input_wide",
        maturity = "stable"
      )
    ),
    list(
      "step_measure_input_wide",
      "io",
      "Convert wide data to measure format",
      app(
        data_format = "tabular_wide",
        ndim = "1d",
        effect = "ingest_measure",
        conflicts_with = "step_measure_input_long",
        maturity = "stable"
      )
    ),
    list(
      "step_measure_output_long",
      "io",
      "Convert measure to long output",
      std_1d(
        "export_tabular",
        data_format = c("measure_list", "measure_nd_list"),
        ndim = c("1d", "nd")
      )
    ),
    list(
      "step_measure_output_wide",
      "io",
      "Convert measure to wide output",
      std_1d(
        "export_tabular",
        data_format = "measure_list",
        ndim = "1d"
      )
    ),

    # Smoothing
    list(
      "step_measure_savitzky_golay",
      "smoothing",
      "Savitzky-Golay smoothing",
      std_1d(
        "smooth_signal",
        axis_spacing = "regular",
        min_points = 5L,
        allow_missing_values = FALSE,
        maturity = "reference_verified"
      )
    ),
    list(
      "step_measure_smooth_ma",
      "smoothing",
      "Moving average smoothing",
      std_1d("smooth_signal", axis_spacing = "regular", min_points = 3L)
    ),
    list(
      "step_measure_smooth_median",
      "smoothing",
      "Median filter smoothing",
      std_1d("smooth_signal", axis_spacing = "regular", min_points = 3L)
    ),
    list(
      "step_measure_smooth_gaussian",
      "smoothing",
      "Gaussian smoothing",
      std_1d("smooth_signal", axis_spacing = "regular", min_points = 3L)
    ),
    list(
      "step_measure_smooth_wavelet",
      "smoothing",
      "Wavelet smoothing",
      std_1d(
        "smooth_signal",
        axis_spacing = "regular",
        min_points = 8L,
        allow_missing_values = FALSE,
        optional_packages = "wavethresh"
      )
    ),
    list(
      "step_measure_filter_fourier",
      "smoothing",
      "Fourier filtering",
      std_1d(
        "smooth_signal",
        axis_spacing = "regular",
        min_points = 4L,
        allow_missing_values = FALSE
      )
    ),

    # Baseline correction
    list(
      "step_measure_baseline_als",
      "baseline",
      "Asymmetric Least Squares",
      std_1d(
        "baseline_correct",
        min_points = 5L,
        allow_missing_values = FALSE,
        maturity = "reference_verified"
      )
    ),
    list(
      "step_measure_baseline_poly",
      "baseline",
      "Polynomial baseline",
      std_1d("baseline_correct", min_points = 4L)
    ),
    list(
      "step_measure_baseline_rf",
      "baseline",
      "Robust fitting baseline",
      std_1d("baseline_correct", min_points = 5L)
    ),
    list(
      "step_measure_baseline_custom",
      "baseline",
      "Custom baseline function",
      std_1d("baseline_correct", min_points = 2L)
    ),
    list(
      "step_measure_baseline_py",
      "baseline",
      "Python pybaselines methods",
      std_1d(
        "baseline_correct",
        min_points = 5L,
        allow_missing_values = FALSE,
        optional_packages = "reticulate"
      )
    ),
    list(
      "step_measure_baseline_rolling",
      "baseline",
      "Rolling ball baseline",
      std_1d("baseline_correct", axis_spacing = "regular", min_points = 5L)
    ),
    list(
      "step_measure_baseline_airpls",
      "baseline",
      "AirPLS baseline",
      std_1d("baseline_correct", min_points = 5L, allow_missing_values = FALSE)
    ),
    list(
      "step_measure_baseline_snip",
      "baseline",
      "SNIP baseline",
      std_1d(
        "baseline_correct",
        axis_spacing = "regular",
        min_points = 5L,
        allow_missing_values = FALSE
      )
    ),
    list(
      "step_measure_baseline_arpls",
      "baseline",
      "arPLS baseline",
      std_1d("baseline_correct", min_points = 5L, allow_missing_values = FALSE)
    ),
    list(
      "step_measure_baseline_aspls",
      "baseline",
      "asPLS baseline",
      std_1d("baseline_correct", min_points = 5L, allow_missing_values = FALSE)
    ),
    list(
      "step_measure_baseline_iarpls",
      "baseline",
      "IarPLS baseline",
      std_1d("baseline_correct", min_points = 5L, allow_missing_values = FALSE)
    ),
    list(
      "step_measure_baseline_fastchrom",
      "baseline",
      "FastChrom chromatographic baseline",
      std_1d("baseline_correct", min_points = 5L, allow_missing_values = FALSE)
    ),
    list(
      "step_measure_baseline_tophat",
      "baseline",
      "Top-hat morphological",
      std_1d("baseline_correct", axis_spacing = "regular", min_points = 5L)
    ),
    list(
      "step_measure_baseline_morph",
      "baseline",
      "Morphological baseline",
      std_1d("baseline_correct", axis_spacing = "regular", min_points = 5L)
    ),
    list(
      "step_measure_baseline_morphological",
      "baseline",
      "Morphological baseline (extended)",
      std_1d("baseline_correct", axis_spacing = "regular", min_points = 5L)
    ),
    list(
      "step_measure_baseline_minima",
      "baseline",
      "Local minima baseline",
      std_1d("baseline_correct", min_points = 5L)
    ),
    list(
      "step_measure_baseline_auto",
      "baseline",
      "Automatic baseline selection",
      std_1d("baseline_correct", min_points = 5L, allow_missing_values = FALSE)
    ),
    list(
      "step_measure_baseline_gpc",
      "baseline",
      "GPC/SEC baseline correction",
      std_1d("baseline_correct", min_points = 5L, maturity = "superseded")
    ),

    # Normalization (sample-wise)
    list(
      "step_measure_normalize_sum",
      "normalization",
      "Sum normalization",
      std_1d("normalize_sample", min_points = 2L)
    ),
    list(
      "step_measure_normalize_max",
      "normalization",
      "Max normalization",
      std_1d("normalize_sample", min_points = 1L)
    ),
    list(
      "step_measure_normalize_range",
      "normalization",
      "Range normalization",
      std_1d("normalize_sample", min_points = 2L)
    ),
    list(
      "step_measure_normalize_vector",
      "normalization",
      "Vector normalization",
      std_1d("normalize_sample", min_points = 2L)
    ),
    list(
      "step_measure_normalize_auc",
      "normalization",
      "AUC normalization",
      std_1d("normalize_sample", min_points = 2L)
    ),
    list(
      "step_measure_normalize_peak",
      "normalization",
      "Peak normalization",
      std_1d("normalize_sample", min_points = 2L)
    ),
    list(
      "step_measure_normalize_istd",
      "normalization",
      "Internal standard normalization",
      std_1d("normalize_sample", min_points = 2L)
    ),
    list(
      "step_measure_snv",
      "normalization",
      "Standard Normal Variate",
      std_1d("normalize_sample", min_points = 2L)
    ),
    list(
      "step_measure_msc",
      "normalization",
      "Multiplicative Scatter Correction",
      std_1d("normalize_sample", min_points = 3L, min_samples = 2L)
    ),
    list(
      "step_measure_emsc",
      "normalization",
      "Extended MSC",
      std_1d("normalize_sample", min_points = 5L, min_samples = 2L)
    ),
    list(
      "step_measure_osc",
      "normalization",
      "Orthogonal Signal Correction",
      std_1d(
        "normalize_sample",
        min_points = 3L,
        min_samples = 2L,
        allow_missing_values = FALSE,
        required_roles = "outcome"
      )
    ),

    # Scaling (variable-wise)
    list(
      "step_measure_center",
      "scaling",
      "Mean centering",
      std_1d("scale_variable", min_samples = 2L)
    ),
    list(
      "step_measure_scale_auto",
      "scaling",
      "Autoscaling",
      std_1d("scale_variable", min_samples = 2L)
    ),
    list(
      "step_measure_scale_pareto",
      "scaling",
      "Pareto scaling",
      std_1d("scale_variable", min_samples = 2L)
    ),
    list(
      "step_measure_scale_range",
      "scaling",
      "Range scaling",
      std_1d("scale_variable", min_samples = 2L)
    ),
    list(
      "step_measure_scale_vast",
      "scaling",
      "VAST scaling",
      std_1d("scale_variable", min_samples = 2L)
    ),

    # Alignment
    list(
      "step_measure_align_shift",
      "alignment",
      "Shift alignment",
      std_1d("align_axis", min_points = 3L, min_samples = 2L)
    ),
    list(
      "step_measure_align_reference",
      "alignment",
      "Reference alignment",
      std_1d("align_axis", min_points = 3L, min_samples = 2L)
    ),
    list(
      "step_measure_align_dtw",
      "alignment",
      "Dynamic time warping",
      std_1d(
        "align_axis",
        excluded_axis_domains = "ft_frequency",
        min_points = 4L,
        min_samples = 2L,
        allow_missing_values = FALSE,
        optional_packages = "dtw"
      )
    ),
    list(
      "step_measure_align_ptw",
      "alignment",
      "Parametric time warping",
      std_1d(
        "align_axis",
        excluded_axis_domains = "ft_frequency",
        min_points = 5L,
        min_samples = 2L,
        allow_missing_values = FALSE,
        optional_packages = "ptw"
      )
    ),
    list(
      "step_measure_align_cow",
      "alignment",
      "Correlation optimized warping",
      std_1d(
        "align_axis",
        axis_spacing = "regular",
        excluded_axis_domains = "ft_frequency",
        min_points = 10L,
        min_samples = 2L,
        allow_missing_values = FALSE
      )
    ),
    list(
      "step_measure_align_icoshift",
      "alignment",
      "Interval-correlated shifting (FFT icoshift)",
      std_1d(
        "align_axis",
        axis_spacing = "regular",
        min_points = 10L,
        min_samples = 2L,
        allow_missing_values = FALSE
      )
    ),

    # Peak operations
    list(
      "step_measure_peaks_detect",
      "peaks",
      "Peak detection",
      std_1d("detect_peaks", min_points = 3L, maturity = "reference_verified")
    ),
    list(
      "step_measure_peaks_integrate",
      "peaks",
      "Peak integration",
      std_1d(
        "quantify_peaks",
        min_points = 3L,
        required_columns = "peaks",
        requires_before = c("io", "peaks"),
        maturity = "reference_verified"
      )
    ),
    list(
      "step_measure_peaks_properties",
      "peaks",
      "Peak shape and chromatographic properties",
      std_1d(
        "quantify_peaks",
        min_points = 3L,
        required_columns = "peaks",
        requires_before = c("io", "peaks")
      )
    ),
    list(
      "step_measure_retention_index",
      "peaks",
      "Kovats and Van den Dool-Kratz retention indexing",
      std_1d(
        "quantify_peaks",
        min_points = 3L,
        required_columns = "peaks",
        requires_before = c("io", "peaks")
      )
    ),
    list(
      "step_measure_peaks_filter",
      "peaks",
      "Peak filtering",
      std_1d(
        "quantify_peaks",
        required_columns = "peaks",
        requires_before = c("io", "peaks")
      )
    ),
    list(
      "step_measure_peaks_to_table",
      "peaks",
      "Convert peaks to table",
      std_1d(
        "extract_features",
        required_columns = "peaks",
        requires_before = c("io", "peaks")
      )
    ),
    list(
      "step_measure_peaks_deconvolve",
      "peaks",
      "Peak deconvolution",
      std_1d(
        "quantify_peaks",
        min_points = 5L,
        allow_missing_values = FALSE,
        required_columns = "peaks",
        requires_before = c("io", "peaks")
      )
    ),

    # Quality control
    list(
      "step_measure_qc_snr",
      "qc",
      "Signal-to-noise ratio",
      std_1d("qc_diagnostics", min_points = 4L)
    ),
    list(
      "step_measure_qc_saturated",
      "qc",
      "Detect saturated signals",
      std_1d("qc_diagnostics", min_points = 1L)
    ),
    list(
      "step_measure_impute",
      "qc",
      "Impute missing values",
      std_1d("qc_diagnostics", min_points = 2L, allow_missing_values = TRUE)
    ),
    list(
      "step_measure_qc_outlier",
      "qc",
      "Outlier detection",
      std_1d(
        "qc_diagnostics",
        min_points = 3L,
        min_samples = 3L,
        allow_missing_values = FALSE
      )
    ),
    list(
      "step_measure_qc_bracket",
      "qc",
      "QC bracketing",
      std_1d(
        "correct_drift",
        data_format = "tabular_features",
        min_samples = 2L,
        required_roles = c("qc", "run_order"),
        requires_before = character()
      )
    ),
    list(
      "step_measure_despike",
      "qc",
      "Spike removal",
      std_1d("smooth_signal", axis_spacing = "regular", min_points = 5L)
    ),

    # Drift correction
    list(
      "step_measure_drift_qc_loess",
      "drift",
      "LOESS drift correction",
      std_1d(
        "correct_drift",
        data_format = c("measure_list", "tabular_features"),
        min_samples = 5L,
        required_roles = c("qc", "run_order"),
        requires_before = character()
      )
    ),
    list(
      "step_measure_drift_linear",
      "drift",
      "Linear drift correction",
      std_1d(
        "correct_drift",
        data_format = "tabular_features",
        min_samples = 3L,
        required_roles = c("qc", "run_order"),
        requires_before = character()
      )
    ),
    list(
      "step_measure_drift_spline",
      "drift",
      "Spline drift correction",
      std_1d(
        "correct_drift",
        data_format = "tabular_features",
        min_samples = 4L,
        required_roles = c("qc", "run_order"),
        requires_before = character()
      )
    ),

    # Region operations
    list(
      "step_measure_trim",
      "regions",
      "Trim spectral range",
      std_1d("modify_region", min_points = 2L)
    ),
    list(
      "step_measure_exclude",
      "regions",
      "Exclude spectral regions",
      std_1d("modify_region", min_points = 2L)
    ),
    list(
      "step_measure_resample",
      "regions",
      "Resample to new grid",
      std_1d("modify_region", min_points = 2L)
    ),
    list(
      "step_measure_interpolate",
      "regions",
      "Interpolate to new grid",
      std_1d("modify_region", min_points = 2L)
    ),

    # Spectral math
    list(
      "step_measure_absorbance",
      "spectral",
      "Transmittance to absorbance",
      std_1d(
        "transform_signal",
        value_domain = "transmittance",
        maturity = "reference_verified"
      )
    ),
    list(
      "step_measure_transmittance",
      "spectral",
      "Absorbance to transmittance",
      std_1d("transform_signal")
    ),
    list(
      "step_measure_log",
      "spectral",
      "Logarithm transformation",
      std_1d("transform_signal", value_domain = "positive")
    ),
    list(
      "step_measure_kubelka_munk",
      "spectral",
      "Kubelka-Munk transformation",
      std_1d("transform_signal", value_domain = "positive")
    ),
    list(
      "step_measure_derivative",
      "spectral",
      "Savitzky-Golay derivative",
      std_1d(
        "transform_signal",
        axis_spacing = "regular",
        min_points = 5L,
        allow_missing_values = FALSE
      )
    ),
    list(
      "step_measure_derivative_gap",
      "spectral",
      "Gap derivative",
      std_1d("transform_signal", axis_spacing = "regular", min_points = 3L)
    ),
    list(
      "step_measure_detrend",
      "spectral",
      "Polynomial detrending",
      std_1d("baseline_correct", min_points = 3L)
    ),

    # Multi-way decomposition
    list(
      "step_measure_parafac",
      "multiway",
      "PARAFAC decomposition",
      std_1d(
        "decompose_multiway",
        data_format = "measure_nd_list",
        ndim = "nd",
        min_points = 4L,
        min_samples = 2L,
        allow_missing_values = TRUE,
        optional_packages = "multiway"
      )
    ),
    list(
      "step_measure_tucker",
      "multiway",
      "Tucker decomposition",
      std_1d(
        "decompose_multiway",
        data_format = "measure_nd_list",
        ndim = "nd",
        min_points = 4L,
        min_samples = 2L,
        allow_missing_values = FALSE,
        optional_packages = "multiway"
      )
    ),
    list(
      "step_measure_mcr_als",
      "multiway",
      "MCR-ALS decomposition",
      std_1d(
        "decompose_multiway",
        data_format = "measure_nd_list",
        ndim = "nd",
        min_points = 4L,
        min_samples = 2L,
        allow_missing_values = FALSE
      )
    ),

    # Multi-channel
    list(
      "step_measure_channel_combine",
      "channel",
      "Combine multiple channels",
      std_1d("combine_channels", min_channels = 2L)
    ),
    list(
      "step_measure_channel_align",
      "channel",
      "Align channel grids",
      std_1d("combine_channels", min_points = 2L, min_channels = 2L)
    ),
    list(
      "step_measure_channel_ratio",
      "channel",
      "Channel ratio calculation",
      std_1d("combine_channels", min_channels = 2L)
    ),

    # Molecular weight (superseded by measure.sec)
    list(
      "step_measure_mw_averages",
      "mw",
      "Mn, Mw, Mz, dispersity",
      std_1d("calculate_mw", min_points = 3L, maturity = "superseded")
    ),
    list(
      "step_measure_mw_fractions",
      "mw",
      "MW fraction calculations",
      std_1d("calculate_mw", min_points = 3L, maturity = "superseded")
    ),
    list(
      "step_measure_mw_distribution",
      "mw",
      "MW distribution curves",
      std_1d("calculate_mw", min_points = 3L, maturity = "superseded")
    ),

    # Calibration
    list(
      "step_measure_calibrate_x",
      "calibration",
      "X-axis calibration",
      std_1d("calibrate_axis", min_points = 2L)
    ),
    list(
      "step_measure_calibrate_y",
      "calibration",
      "Y-axis calibration",
      std_1d("calibrate_axis", min_points = 1L)
    ),

    # Feature engineering
    list(
      "step_measure_integrals",
      "features",
      "Spectral integrals",
      std_1d(
        "extract_features",
        min_points = 2L,
        maturity = "reference_verified"
      )
    ),
    list(
      "step_measure_ratios",
      "features",
      "Spectral ratios",
      std_1d("extract_features", min_points = 2L)
    ),
    list(
      "step_measure_moments",
      "features",
      "Statistical moments",
      std_1d("extract_features", min_points = 2L)
    ),
    list(
      "step_measure_bin",
      "features",
      "Spectral binning",
      std_1d("extract_features", min_points = 2L)
    ),

    # Augmentation
    list(
      "step_measure_augment_noise",
      "augmentation",
      "Add random noise",
      std_1d("augment_data", min_points = 1L)
    ),
    list(
      "step_measure_augment_shift",
      "augmentation",
      "Random x-axis shift",
      std_1d("augment_data", min_points = 2L)
    ),
    list(
      "step_measure_augment_scale",
      "augmentation",
      "Random intensity scaling",
      std_1d("augment_data", min_points = 1L)
    ),

    # Reference operations
    list(
      "step_measure_subtract_blank",
      "reference",
      "Subtract blank signal",
      std_1d("subtract_reference", min_points = 2L, required_roles = "blank")
    ),
    list(
      "step_measure_subtract_reference",
      "reference",
      "Subtract reference",
      std_1d(
        "subtract_reference",
        min_points = 2L,
        required_roles = "reference"
      )
    ),
    list(
      "step_measure_ratio_reference",
      "reference",
      "Ratio to reference",
      std_1d(
        "subtract_reference",
        min_points = 2L,
        required_roles = "reference"
      )
    ),

    # Corrections
    list(
      "step_measure_dilution_correct",
      "correction",
      "Dilution correction",
      std_1d(
        "correct_matrix",
        data_format = "tabular_features",
        required_roles = "dilution",
        requires_before = character()
      )
    ),
    list(
      "step_measure_surrogate_recovery",
      "correction",
      "Surrogate recovery",
      std_1d(
        "correct_matrix",
        data_format = "tabular_features",
        required_roles = "surrogate",
        requires_before = character()
      )
    ),
    list(
      "step_measure_standard_addition",
      "correction",
      "Standard addition",
      std_1d(
        "correct_matrix",
        data_format = "tabular_features",
        min_samples = 3L,
        required_roles = "standard",
        requires_before = character()
      )
    ),
    list(
      "step_measure_batch_reference",
      "correction",
      "Batch reference correction",
      std_1d(
        "correct_matrix",
        data_format = "tabular_features",
        min_samples = 2L,
        required_roles = c("batch", "reference"),
        requires_before = character()
      )
    ),

    # General
    list(
      "step_measure_map",
      "general",
      "Apply custom function",
      std_1d(
        "transform_signal",
        data_format = c("measure_list", "measure_nd_list"),
        ndim = c("1d", "nd")
      )
    )
  )

  for (s in core_steps) {
    register_measure_step(
      step_name = s[[1L]],
      pack_name = "measure",
      category = s[[2L]],
      description = s[[3L]],
      applicability = s[[4L]]
    )
  }
  invisible(NULL)
}


# ==============================================================================
# Registration Functions (exported)
# ==============================================================================

#' Register a Technique Pack
#'
#' Registers an external technique pack with the measure package. This function
#' should be called from the `.onLoad()` function of technique pack packages.
#'
#' @param pack_name Package name (e.g., `"measure.sec"`). Use `pkgname` from
#'   `.onLoad()` for portability.
#' @param technique Technique name (e.g., `"SEC/GPC"`, `"FTIR"`, `"Raman"`).
#' @param version Package version. If `NULL`, attempts to retrieve from
#'   installed package.
#' @param description Brief description of the technique pack.
#' @param applicability Optional [measure_pack_applicability()] declaration
#'   describing which data formats, dimensionalities, and roles this pack
#'   supports.
#'
#' @return Invisible `TRUE`.
#'
#' @details
#' Call `register_measure_pack()` from your technique pack's `.onLoad()` hook
#' (typically in `R/zzz.R`):
#'
#' ```r
#' .onLoad <- function(libname, pkgname) {
#'   if (requireNamespace("measure", quietly = TRUE)) {
#'     measure::register_measure_pack(
#'       pack_name = pkgname,
#'       technique = "SEC/GPC",
#'       description = "Size Exclusion Chromatography"
#'     )
#'   }
#' }
#' ```
#'
#' @seealso [register_measure_step()], [measure_packs()],
#'   [measure_pack_applicability()]
#' @export
register_measure_pack <- function(
  pack_name,
  technique,
  version = NULL,
  description = NULL,
  applicability = NULL
) {
  call <- rlang::current_env()
  if (
    !is.null(applicability) &&
      !inherits(applicability, "measure_pack_applicability")
  ) {
    cli::cli_abort(
      "{.arg applicability} must be a {.cls measure_pack_applicability} object or {.code NULL}.",
      call = call
    )
  }

  version <- if (is.null(version)) {
    tryCatch(
      as.character(utils::packageVersion(pack_name)),
      error = function(e) "0.0.0"
    )
  } else {
    as.character(version)
  }

  .measure_registry$packs[[pack_name]] <- list(
    name = pack_name,
    technique = technique,
    version = version,
    description = description %||% "",
    applicability = applicability,
    registered_at = Sys.time()
  )
  invisible(TRUE)
}


#' Register a Step from a Technique Pack
#'
#' Registers a recipe step with the measure package. This function should be
#' called from the `.onLoad()` function of technique pack packages after
#' registering the pack with [register_measure_pack()].
#'
#' Registration is idempotent: calling this function multiple times with the
#' same `pack_name` and `step_name` will update rather than duplicate the entry.
#'
#' @param step_name Full step function name (e.g., `"step_sec_mw_averages"`).
#' @param pack_name Source package name. Use `pkgname` from `.onLoad()`.
#' @param category Step category (e.g., `"preprocessing"`, `"calculation"`).
#' @param description Brief description of what the step does.
#' @param technique Technique name. If `NULL`, inherits from the registered pack.
#' @param applicability Optional [measure_step_applicability()] metadata
#'   describing structural inputs, required context, effect, preconditions, and
#'   maturity for [measure_applicable_steps()].
#'
#' @return Invisible `TRUE`.
#'
#' @details
#' Call `register_measure_step()` from your technique pack's `.onLoad()` hook
#' (typically in `R/zzz.R`):
#'
#' ```r
#' measure::register_measure_step(
#'   step_name = "step_sec_mw_averages",
#'   pack_name = pkgname,
#'   category = "calculation",
#'   description = "Calculate Mn, Mw, Mz, dispersity",
#'   applicability = measure::measure_step_applicability(
#'     data_format = "measure_list",
#'     ndim = "1d",
#'     effect = "calculate_mw"
#'   )
#' )
#' ```
#'
#' @seealso [register_measure_pack()], [measure_steps()],
#'   [measure_step_applicability()], [measure_applicable_steps()]
#' @export
register_measure_step <- function(
  step_name,
  pack_name,
  category = "processing",
  description = "",
  technique = NULL,
  applicability = NULL
) {
  call <- rlang::current_env()
  if (
    !is.null(applicability) &&
      !inherits(applicability, "measure_step_applicability")
  ) {
    cli::cli_abort(
      "{.arg applicability} must be a {.cls measure_step_applicability} object or {.code NULL}.",
      call = call
    )
  }

  # Get technique from pack if not specified
  tech <- technique %||%
    {
      pack_info <- .measure_registry$packs[[pack_name]]
      if (is.null(pack_info)) "unknown" else pack_info$technique
    }

  new_step <- data.frame(
    step_name = step_name,
    pack_name = pack_name,
    category = category,
    description = description,
    technique = tech,
    stringsAsFactors = FALSE
  )

  # Idempotent: de-duplicate on (pack_name, step_name)
  existing <- .measure_registry$steps
  keep <- !(existing$pack_name == pack_name & existing$step_name == step_name)
  .measure_registry$steps <- rbind(existing[keep, , drop = FALSE], new_step)

  key <- paste0(pack_name, "::", step_name)
  if (is.null(.measure_registry$step_applicability)) {
    .measure_registry$step_applicability <- list()
  }
  .measure_registry$step_applicability[[key]] <- applicability

  invisible(TRUE)
}


# ==============================================================================
# Discovery Functions (exported)
# ==============================================================================

#' List Registered Technique Packs
#'
#' Returns a tibble of all registered technique packs, including the core
#' `measure` package.
#'
#' @param include_applicability Logical. If `TRUE`, includes the
#'   `applicability` list-column holding each pack's
#'   [measure_pack_applicability()] declaration (or `NULL`). Defaults to
#'   `FALSE` for compact output.
#'
#' @return A tibble with columns:
#'   - `name`: Package name
#'   - `technique`: Technique category (e.g., "general", "SEC/GPC")
#'   - `version`: Package version
#'   - `description`: Brief description
#'   - `applicability`: (only when `include_applicability = TRUE`) list-column
#'     of `measure_pack_applicability` objects or `NULL`.
#'
#' @examples
#' measure_packs()
#'
#' @seealso [measure_steps()], [register_measure_pack()],
#'   [measure_applicable_packs()]
#' @export
measure_packs <- function(include_applicability = FALSE) {
  packs <- .measure_registry$packs

  if (length(packs) == 0) {
    out <- tibble::tibble(
      name = character(),
      technique = character(),
      version = character(),
      description = character()
    )
    if (isTRUE(include_applicability)) {
      out$applicability <- list()
    }
    return(out)
  }

  out <- tibble::tibble(
    name = unname(vapply(packs, `[[`, character(1), "name")),
    technique = unname(vapply(packs, `[[`, character(1), "technique")),
    version = unname(vapply(packs, `[[`, character(1), "version")),
    description = unname(vapply(packs, `[[`, character(1), "description"))
  )
  if (isTRUE(include_applicability)) {
    out$applicability <- unname(lapply(packs, function(p) p$applicability))
  }
  out
}


#' List Available Steps
#'
#' Returns a tibble of all registered recipe steps from measure and any loaded
#' technique packs. Results can be filtered by pack, category, or technique.
#'
#' @param packs Character vector of pack names to include. If `NULL`, includes
#'   all packs.
#' @param categories Character vector of step categories to include. If `NULL`,
#'   includes all categories.
#' @param techniques Character vector of techniques to include. If `NULL`,
#'   includes all techniques.
#' @param include_applicability Logical. If `TRUE`, includes `effect`,
#'   `maturity`, and the `applicability` list-column holding each step's
#'   [measure_step_applicability()] metadata. Defaults to `FALSE`.
#'
#' @return A tibble with columns:
#'   - `step_name`: Function name (e.g., "step_measure_baseline_als")
#'   - `pack_name`: Source package name
#'   - `category`: Step category (e.g., "baseline", "smoothing")
#'   - `description`: Brief description
#'   - `technique`: Technique (e.g., "general", "SEC/GPC")
#'   - `effect`, `maturity`, `applicability` (only when
#'     `include_applicability = TRUE`).
#'
#' @examples
#' # List all steps
#' measure_steps()
#'
#' # List only baseline correction steps
#' measure_steps(categories = "baseline")
#'
#' # List steps with applicability declarations
#' measure_steps(categories = "smoothing", include_applicability = TRUE)
#'
#' @seealso [measure_packs()], [register_measure_step()],
#'   [measure_applicable_steps()]
#' @export
measure_steps <- function(
  packs = NULL,
  categories = NULL,
  techniques = NULL,
  include_applicability = FALSE
) {
  steps <- tibble::as_tibble(.measure_registry$steps)

  # Use .data/.env to avoid column/argument name collision (dplyr data masking)
  if (!is.null(packs)) {
    steps <- dplyr::filter(steps, .data$pack_name %in% .env$packs)
  }
  if (!is.null(categories)) {
    steps <- dplyr::filter(steps, .data$category %in% .env$categories)
  }
  if (!is.null(techniques)) {
    steps <- dplyr::filter(steps, .data$technique %in% .env$techniques)
  }

  if (isTRUE(include_applicability)) {
    app_map <- .measure_registry$step_applicability %||% list()
    keys <- paste0(steps$pack_name, "::", steps$step_name)
    apps <- lapply(keys, function(k) app_map[[k]])
    steps$effect <- vapply(
      apps,
      function(a) if (is.null(a)) NA_character_ else a$effect,
      character(1)
    )
    steps$maturity <- vapply(
      apps,
      function(a) if (is.null(a)) NA_character_ else a$maturity,
      character(1)
    )
    steps$applicability <- apps
  }

  steps
}
