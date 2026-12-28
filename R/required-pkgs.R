# Register only Measure's concrete classes. A method on 'step' would also
# change dependency discovery for steps supplied by other packages.
#' @rawNamespace
#' S3method(required_pkgs,step_measure_align_cow,.measure_step_packages)
#' S3method(required_pkgs,step_measure_align_icoshift,.measure_step_packages)
#' S3method(required_pkgs,step_measure_align_reference,.measure_step_packages)
#' S3method(required_pkgs,step_measure_align_shift,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_airpls,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_arpls,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_aspls,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_auto,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_fastchrom,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_iarpls,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_minima,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_morph,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_morphological,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_rolling,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_snip,.measure_step_packages)
#' S3method(required_pkgs,step_measure_baseline_tophat,.measure_step_packages)
#' S3method(required_pkgs,step_measure_batch_reference,.measure_step_packages)
#' S3method(required_pkgs,step_measure_channel_align,.measure_step_packages)
#' S3method(required_pkgs,step_measure_channel_combine,.measure_step_packages)
#' S3method(required_pkgs,step_measure_channel_ratio,.measure_step_packages)
#' S3method(required_pkgs,step_measure_despike,.measure_step_packages)
#' S3method(required_pkgs,step_measure_dilution_correct,.measure_step_packages)
#' S3method(required_pkgs,step_measure_drift_linear,.measure_step_packages)
#' S3method(required_pkgs,step_measure_drift_qc_loess,.measure_step_packages)
#' S3method(required_pkgs,step_measure_drift_spline,.measure_step_packages)
#' S3method(required_pkgs,step_measure_exclude,.measure_step_packages)
#' S3method(required_pkgs,step_measure_filter_fourier,.measure_step_packages)
#' S3method(required_pkgs,step_measure_impute,.measure_step_packages)
#' S3method(required_pkgs,step_measure_input_long,.measure_step_packages)
#' S3method(required_pkgs,step_measure_input_wide,.measure_step_packages)
#' S3method(required_pkgs,step_measure_interpolate,.measure_step_packages)
#' S3method(required_pkgs,step_measure_map,.measure_step_packages)
#' S3method(required_pkgs,step_measure_mcr_als,.measure_step_packages)
#' S3method(required_pkgs,step_measure_msc,.measure_step_packages)
#' S3method(required_pkgs,step_measure_output_long,.measure_step_packages)
#' S3method(required_pkgs,step_measure_output_wide,.measure_step_packages)
#' S3method(required_pkgs,step_measure_peaks_filter,.measure_step_packages)
#' S3method(required_pkgs,step_measure_peaks_integrate,.measure_step_packages)
#' S3method(required_pkgs,step_measure_peaks_properties,.measure_step_packages)
#' S3method(required_pkgs,step_measure_peaks_to_table,.measure_step_packages)
#' S3method(required_pkgs,step_measure_qc_bracket,.measure_step_packages)
#' S3method(required_pkgs,step_measure_qc_outlier,.measure_step_packages)
#' S3method(required_pkgs,step_measure_qc_saturated,.measure_step_packages)
#' S3method(required_pkgs,step_measure_qc_snr,.measure_step_packages)
#' S3method(required_pkgs,step_measure_retention_index,.measure_step_packages)
#' S3method(required_pkgs,step_measure_smooth_gaussian,.measure_step_packages)
#' S3method(required_pkgs,step_measure_smooth_ma,.measure_step_packages)
#' S3method(required_pkgs,step_measure_smooth_median,.measure_step_packages)
#' S3method(required_pkgs,step_measure_snv,.measure_step_packages)
#' S3method(required_pkgs,step_measure_standard_addition,.measure_step_packages)
#' S3method(required_pkgs,step_measure_surrogate_recovery,.measure_step_packages)
#' S3method(required_pkgs,step_measure_trim,.measure_step_packages)
.measure_step_packages <- function(x, ...) {
  "measure"
}

#' @export
required_pkgs.step_measure_parafac <- function(x, ...) {
  c("measure", "multiway")
}

#' @export
required_pkgs.step_measure_tucker <- function(x, ...) {
  c("measure", "multiway")
}

# Technique packs register detectors and peak models when they load. Report
# only the providers used by this step, even if more packs are registered.
#' @export
required_pkgs.step_measure_peaks_detect <- function(x, ...) {
  detector <- get_peak_algorithm(x$algorithm)
  unique(c("measure", detector$pack_name))
}

#' @export
required_pkgs.step_measure_peaks_deconvolve <- function(x, ...) {
  candidates <- x$model
  if (is_peak_model(candidates)) {
    candidates <- candidates$name
  } else if (identical(candidates, "auto")) {
    candidates <- .auto_deconv_candidates
  }
  models <- peak_models()
  unique(c("measure", models$pack_name[models$name %in% candidates]))
}
