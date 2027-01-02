# Package index

## Input Steps

Convert raw data to measure’s internal format

- [`step_measure_input_wide()`](https://jameshwade.github.io/measure/dev/reference/step_measure_input_wide.md)
  : Ingest Measurements in Separate Columns
- [`step_measure_input_long()`](https://jameshwade.github.io/measure/dev/reference/step_measure_input_long.md)
  : Ingest Measurements from a Single Column

## Processing Steps

Apply spectral preprocessing transformations

- [`step_measure_savitzky_golay()`](https://jameshwade.github.io/measure/dev/reference/step_measure_savitzky_golay.md)
  : Savitzky-Golay Pre-Processing
- [`step_measure_snv()`](https://jameshwade.github.io/measure/dev/reference/step_measure_snv.md)
  : Standard Normal Variate (SNV) Transformation
- [`step_measure_msc()`](https://jameshwade.github.io/measure/dev/reference/step_measure_msc.md)
  : Multiplicative Scatter Correction (MSC)
- [`step_measure_map()`](https://jameshwade.github.io/measure/dev/reference/step_measure_map.md)
  : Apply a Custom Function to Measurements

## Multi-Channel Operations

Align, combine, and compute ratios between measurement channels

- [`step_measure_channel_align()`](https://jameshwade.github.io/measure/dev/reference/step_measure_channel_align.md)
  : Align Multiple Channels to a Common Grid
- [`step_measure_channel_combine()`](https://jameshwade.github.io/measure/dev/reference/step_measure_channel_combine.md)
  : Combine Multiple Channels
- [`step_measure_channel_ratio()`](https://jameshwade.github.io/measure/dev/reference/step_measure_channel_ratio.md)
  : Compute Ratios Between Channels

## Spectral Math

Mathematical transformations for spectral data

- [`step_measure_absorbance()`](https://jameshwade.github.io/measure/dev/reference/step_measure_absorbance.md)
  : Convert Transmittance to Absorbance
- [`step_measure_transmittance()`](https://jameshwade.github.io/measure/dev/reference/step_measure_transmittance.md)
  : Convert Absorbance to Transmittance
- [`step_measure_log()`](https://jameshwade.github.io/measure/dev/reference/step_measure_log.md)
  : Log Transformation
- [`step_measure_kubelka_munk()`](https://jameshwade.github.io/measure/dev/reference/step_measure_kubelka_munk.md)
  : Kubelka-Munk Transformation
- [`step_measure_derivative()`](https://jameshwade.github.io/measure/dev/reference/step_measure_derivative.md)
  : Simple Finite Difference Derivatives
- [`step_measure_derivative_gap()`](https://jameshwade.github.io/measure/dev/reference/step_measure_derivative_gap.md)
  : Gap (Norris-Williams) Derivatives

## Region Operations

Trim, exclude, and resample measurement regions

- [`step_measure_trim()`](https://jameshwade.github.io/measure/dev/reference/step_measure_trim.md)
  : Trim Measurements to Specified Range
- [`step_measure_exclude()`](https://jameshwade.github.io/measure/dev/reference/step_measure_exclude.md)
  : Exclude Measurement Ranges
- [`step_measure_resample()`](https://jameshwade.github.io/measure/dev/reference/step_measure_resample.md)
  : Resample Measurements to New Grid
- [`step_measure_interpolate()`](https://jameshwade.github.io/measure/dev/reference/step_measure_interpolate.md)
  : Interpolate Gaps in Measurement Data

## Sample-wise Normalization

Normalize each spectrum independently

- [`step_measure_normalize_auc()`](https://jameshwade.github.io/measure/dev/reference/step_measure_normalize_auc.md)
  : Normalize by Area Under Curve
- [`step_measure_normalize_istd()`](https://jameshwade.github.io/measure/dev/reference/step_measure_normalize_istd.md)
  : Internal Standard Normalization
- [`step_measure_normalize_max()`](https://jameshwade.github.io/measure/dev/reference/step_measure_normalize_max.md)
  : Normalize by Maximum Value
- [`step_measure_normalize_peak()`](https://jameshwade.github.io/measure/dev/reference/step_measure_normalize_peak.md)
  : Normalize to a Specific Peak Region
- [`step_measure_normalize_range()`](https://jameshwade.github.io/measure/dev/reference/step_measure_normalize_range.md)
  : Normalize to Range 0-1
- [`step_measure_normalize_sum()`](https://jameshwade.github.io/measure/dev/reference/step_measure_normalize_sum.md)
  : Normalize by Sum (Total Intensity)
- [`step_measure_normalize_vector()`](https://jameshwade.github.io/measure/dev/reference/step_measure_normalize_vector.md)
  : Normalize by L2 (Euclidean) Norm

## Variable-wise Scaling

Scale across samples at each measurement location

- [`step_measure_center()`](https://jameshwade.github.io/measure/dev/reference/step_measure_center.md)
  : Mean Centering
- [`step_measure_scale_auto()`](https://jameshwade.github.io/measure/dev/reference/step_measure_scale_auto.md)
  : Auto-Scaling (Z-Score Normalization)
- [`step_measure_scale_pareto()`](https://jameshwade.github.io/measure/dev/reference/step_measure_scale_pareto.md)
  : Pareto Scaling
- [`step_measure_scale_range()`](https://jameshwade.github.io/measure/dev/reference/step_measure_scale_range.md)
  : Range Scaling
- [`step_measure_scale_vast()`](https://jameshwade.github.io/measure/dev/reference/step_measure_scale_vast.md)
  : VAST Scaling (Variable Stability Scaling)

## Reference-Based Corrections

Blank subtraction and reference corrections

- [`step_measure_subtract_blank()`](https://jameshwade.github.io/measure/dev/reference/step_measure_subtract_blank.md)
  : Subtract Blank Measurement
- [`step_measure_subtract_reference()`](https://jameshwade.github.io/measure/dev/reference/step_measure_subtract_reference.md)
  : Subtract or Divide by Reference Spectrum
- [`step_measure_ratio_reference()`](https://jameshwade.github.io/measure/dev/reference/step_measure_ratio_reference.md)
  : Compute Ratio to Reference Spectrum

## Calibration

X-axis and Y-axis calibration steps

- [`step_measure_calibrate_x()`](https://jameshwade.github.io/measure/dev/reference/step_measure_calibrate_x.md)
  : Apply X-Axis Calibration
- [`step_measure_calibrate_y()`](https://jameshwade.github.io/measure/dev/reference/step_measure_calibrate_y.md)
  : Apply Y-Axis Calibration (Response Factor)

## Output Steps and Tables

Prepare modeling data or extract tables from processed measurements

- [`step_measure_output_wide()`](https://jameshwade.github.io/measure/dev/reference/step_measure_output_wide.md)
  : Reorganize Measurements to Separate Columns
- [`step_measure_output_long()`](https://jameshwade.github.io/measure/dev/reference/step_measure_output_long.md)
  : Reorganize Measurements to Long Format
- [`measure_summary_table()`](https://jameshwade.github.io/measure/dev/reference/measure_summary_table.md)
  [`measure_slice_table()`](https://jameshwade.github.io/measure/dev/reference/measure_summary_table.md)
  : Export processed measurements as tables

## Processed Measurement Results

Plot processed signals and render reports with technique-specific
sections

- [`measure_results()`](https://jameshwade.github.io/measure/dev/reference/measure_results.md)
  [`summary(`*`<measure_results>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_results.md)
  [`print(`*`<measure_results>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_results.md)
  : Create a processed measurement results object
- [`measure_report_sections()`](https://jameshwade.github.io/measure/dev/reference/measure_report_sections.md)
  : Build report sections for processed measurements
- [`render_measure_report()`](https://jameshwade.github.io/measure/dev/reference/render_measure_report.md)
  : Render processed measurement results

## Peak Operations

Peak detection, integration, and analysis for chromatography

- [`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md)
  : Detect Peaks in Measurements
- [`peak_detection_cwt`](https://jameshwade.github.io/measure/dev/reference/peak_detection_cwt.md)
  : Wavelet Peak Detection
- [`step_measure_peaks_integrate()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_integrate.md)
  : Integrate Peak Areas
- [`step_measure_peaks_properties()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_properties.md)
  : Calculate Peak Properties
- [`step_measure_peaks_filter()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_filter.md)
  : Filter Peaks by Criteria
- [`step_measure_peaks_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_deconvolve.md)
  : Deconvolve Overlapping Peaks
- [`step_measure_peaks_to_table()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_to_table.md)
  : Convert Peaks to Tidy Table
- [`new_peaks_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_peaks_tbl.md)
  : Create a new peaks tibble
- [`new_peaks_list()`](https://jameshwade.github.io/measure/dev/reference/new_peaks_list.md)
  : Create a new peaks list
- [`is_peaks_list()`](https://jameshwade.github.io/measure/dev/reference/is_peaks_list.md)
  : Test if object is a peaks list
- [`find_peaks_cols()`](https://jameshwade.github.io/measure/dev/reference/find_peaks_cols.md)
  : Find peaks columns in a data frame

## Peak Algorithm Registry

Registration and discovery for peak detection algorithms

- [`peak_algorithms()`](https://jameshwade.github.io/measure/dev/reference/peak_algorithms.md)
  : List Available Peak Detection Algorithms
- [`get_peak_algorithm()`](https://jameshwade.github.io/measure/dev/reference/get_peak_algorithm.md)
  : Get a Peak Detection Algorithm
- [`has_peak_algorithm()`](https://jameshwade.github.io/measure/dev/reference/has_peak_algorithm.md)
  : Check if a Peak Algorithm Exists
- [`register_peak_algorithm()`](https://jameshwade.github.io/measure/dev/reference/register_peak_algorithm.md)
  : Register a Peak Detection Algorithm
- [`unregister_peak_algorithm()`](https://jameshwade.github.io/measure/dev/reference/unregister_peak_algorithm.md)
  : Unregister a Peak Detection Algorithm

## Peak Model Classes

S3 class architecture for peak shape models used in deconvolution

- [`new_peak_model()`](https://jameshwade.github.io/measure/dev/reference/new_peak_model.md)
  : Create a Peak Model Object
- [`is_peak_model()`](https://jameshwade.github.io/measure/dev/reference/is_peak_model.md)
  : Test if Object is a Peak Model
- [`create_peak_model()`](https://jameshwade.github.io/measure/dev/reference/create_peak_model.md)
  : Create a Peak Model by Name
- [`has_peak_model()`](https://jameshwade.github.io/measure/dev/reference/has_peak_model.md)
  : Check if a Peak Model Exists
- [`peak_models()`](https://jameshwade.github.io/measure/dev/reference/peak_models.md)
  : List Available Peak Models
- [`register_peak_model()`](https://jameshwade.github.io/measure/dev/reference/register_peak_model.md)
  : Register a Peak Model
- [`unregister_peak_model()`](https://jameshwade.github.io/measure/dev/reference/unregister_peak_model.md)
  : Unregister a Peak Model
- [`peak_model_value()`](https://jameshwade.github.io/measure/dev/reference/peak_model_value.md)
  : Evaluate Peak Model
- [`peak_model_gradient()`](https://jameshwade.github.io/measure/dev/reference/peak_model_gradient.md)
  : Calculate Peak Model Gradient
- [`peak_model_gradient_numerical()`](https://jameshwade.github.io/measure/dev/reference/peak_model_gradient_numerical.md)
  : Numerical Gradient for Peak Model
- [`peak_model_bounds()`](https://jameshwade.github.io/measure/dev/reference/peak_model_bounds.md)
  : Get Parameter Bounds for Optimization
- [`peak_model_initial_guess()`](https://jameshwade.github.io/measure/dev/reference/peak_model_initial_guess.md)
  : Generate Initial Parameter Guess
- [`peak_model_area()`](https://jameshwade.github.io/measure/dev/reference/peak_model_area.md)
  : Calculate Peak Area
- [`peak_model_param_names()`](https://jameshwade.github.io/measure/dev/reference/peak_model_param_names.md)
  : Get Parameter Names from Peak Model
- [`validate_peak_model_params()`](https://jameshwade.github.io/measure/dev/reference/validate_peak_model_params.md)
  : Validate Peak Model Parameters
- [`sum_peak_models()`](https://jameshwade.github.io/measure/dev/reference/sum_peak_models.md)
  : Sum Multiple Peak Models

## Built-in Peak Models

Core peak shape models for deconvolution

- [`gaussian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/gaussian_peak_model.md)
  : Create Gaussian Peak Model
- [`emg_peak_model()`](https://jameshwade.github.io/measure/dev/reference/emg_peak_model.md)
  : Create EMG Peak Model
- [`bemg_peak_model()`](https://jameshwade.github.io/measure/dev/reference/bemg_peak_model.md)
  : Create Bi-Exponentially Modified Gaussian (BEMG) Peak Model
- [`fraser_suzuki_peak_model()`](https://jameshwade.github.io/measure/dev/reference/fraser_suzuki_peak_model.md)
  : Create Fraser-Suzuki Skewed Gaussian Peak Model
- [`ghvl_peak_model()`](https://jameshwade.github.io/measure/dev/reference/ghvl_peak_model.md)
  : Create a generalized Haarhoff-Van der Linde peak model
- [`bigaussian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/bigaussian_peak_model.md)
  : Create Bi-Gaussian Peak Model
- [`lorentzian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/lorentzian_peak_model.md)
  : Create Lorentzian Peak Model

## Peak Deconvolution Utilities

Optimization, initialization, and quality assessment helpers

- [`optimize_deconvolution()`](https://jameshwade.github.io/measure/dev/reference/optimize_deconvolution.md)
  : Optimize Peak Deconvolution
- [`initialize_peak_params()`](https://jameshwade.github.io/measure/dev/reference/initialize_peak_params.md)
  : Smart Parameter Initialization for Peak Deconvolution
- [`add_param_jitter()`](https://jameshwade.github.io/measure/dev/reference/add_param_jitter.md)
  : Add Jitter to Parameters for Multi-Start Optimization
- [`assess_deconv_quality()`](https://jameshwade.github.io/measure/dev/reference/assess_deconv_quality.md)
  : Assess Deconvolution Quality
- [`check_quality_gates()`](https://jameshwade.github.io/measure/dev/reference/check_quality_gates.md)
  : Check if Fit Passes Quality Gates

## LC-DAD/PDA analysis

Prepare diode-array runs, check spectral homogeneity, separate
overlapping peaks, and pass the results on with their evidence

- [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md)
  : Prepare a diode-array run for analysis
- [`measure_dad_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_trace.md)
  : Read one band of a DAD run as a chromatogram
- [`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md)
  : Check an array against the digest in a DAD result
- [`measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_peaks.md)
  : Find peak windows in a DAD run
- [`measure_dad_purity()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_purity.md)
  : Check a DAD peak for more than one spectrum
- [`measure_dad_engines()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_engines.md)
  : Compare the engines that can decompose a DAD run
- [`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
  : Separate overlapping peaks in a DAD run
- [`measure_dad_candidate()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_candidate.md)
  : View another component count from a DAD decomposition
- [`measure_dad_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_settings.md)
  [`write_measure_dad_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_settings.md)
  [`read_measure_dad_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_settings.md)
  : Settings for DAD processing, and files that hold them
- [`measure_dad_process()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md)
  [`measure_dad_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md)
  : Process one DAD run or a batch with the same settings
- [`measure_dad_observations()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_observations.md)
  : Turn DAD components into observations for run-to-run matching
- [`measure_dad_refine()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_refine.md)
  : Refit a batch with one spectrum per compound
- [`measure_dad_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_quantify.md)
  : Calibrate and quantify one DAD track
- [`write_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)
  [`read_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)
  : Save and read the evidence behind a DAD result
- [`autoplot(`*`<measure_dad_deconvolution>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_deconvolution.md)
  : Plot a DAD decomposition
- [`autoplot(`*`<measure_dad_peaks>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_peaks.md)
  : Plot the peak windows of a DAD run
- [`autoplot(`*`<measure_dad_run>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md)
  [`autoplot(`*`<measure_dad_batch>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md)
  : Plot a processed DAD run or batch
- [`autoplot(`*`<measure_dad_signal>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_signal.md)
  : Plot a prepared DAD run

## Smoothing & Noise Reduction

Noise reduction and spike removal steps

- [`step_measure_smooth_ma()`](https://jameshwade.github.io/measure/dev/reference/step_measure_smooth_ma.md)
  : Moving Average Smoothing
- [`step_measure_smooth_median()`](https://jameshwade.github.io/measure/dev/reference/step_measure_smooth_median.md)
  : Median Filter Smoothing
- [`step_measure_smooth_gaussian()`](https://jameshwade.github.io/measure/dev/reference/step_measure_smooth_gaussian.md)
  : Gaussian Kernel Smoothing
- [`step_measure_smooth_wavelet()`](https://jameshwade.github.io/measure/dev/reference/step_measure_smooth_wavelet.md)
  : Wavelet Denoising
- [`step_measure_filter_fourier()`](https://jameshwade.github.io/measure/dev/reference/step_measure_filter_fourier.md)
  : Fourier Low-Pass Filtering
- [`step_measure_despike()`](https://jameshwade.github.io/measure/dev/reference/step_measure_despike.md)
  : Remove Spikes and Outliers from Measurements

## Alignment & Registration

Spectral alignment and shift correction

- [`step_measure_align_shift()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_shift.md)
  : Shift Alignment via Cross-Correlation
- [`step_measure_align_reference()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_reference.md)
  : Align to Reference Spectrum
- [`step_measure_align_dtw()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_dtw.md)
  : Dynamic Time Warping Alignment
- [`step_measure_align_ptw()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_ptw.md)
  : Parametric Time Warping Alignment
- [`step_measure_align_cow()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_cow.md)
  : Correlation Optimized Warping Alignment
- [`step_measure_align_icoshift()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_icoshift.md)
  : Interval-Correlated Shifting (icoshift) Alignment

## Quality Control

Quality metrics and data cleaning

- [`step_measure_qc_snr()`](https://jameshwade.github.io/measure/dev/reference/step_measure_qc_snr.md)
  : Calculate Signal-to-Noise Ratio
- [`step_measure_qc_saturated()`](https://jameshwade.github.io/measure/dev/reference/step_measure_qc_saturated.md)
  : Detect Saturated Measurements
- [`step_measure_qc_outlier()`](https://jameshwade.github.io/measure/dev/reference/step_measure_qc_outlier.md)
  : Detect Outlier Samples
- [`step_measure_impute()`](https://jameshwade.github.io/measure/dev/reference/step_measure_impute.md)
  : Impute Missing Values in Measurements

## Tunable Parameters

Parameters for hyperparameter tuning with dials

- [`window_side()`](https://jameshwade.github.io/measure/dev/reference/window_side.md)
  [`differentiation_order()`](https://jameshwade.github.io/measure/dev/reference/window_side.md)
  : Parameter for measure steps
- [`baseline_lambda()`](https://jameshwade.github.io/measure/dev/reference/baseline_lambda.md)
  [`baseline_asymmetry()`](https://jameshwade.github.io/measure/dev/reference/baseline_lambda.md)
  [`baseline_degree()`](https://jameshwade.github.io/measure/dev/reference/baseline_lambda.md)
  [`baseline_half_window()`](https://jameshwade.github.io/measure/dev/reference/baseline_lambda.md)
  [`baseline_span()`](https://jameshwade.github.io/measure/dev/reference/baseline_lambda.md)
  [`baseline_alpha()`](https://jameshwade.github.io/measure/dev/reference/baseline_lambda.md)
  [`baseline_window()`](https://jameshwade.github.io/measure/dev/reference/baseline_lambda.md)
  : Parameters for baseline correction steps
- [`peak_location_min()`](https://jameshwade.github.io/measure/dev/reference/peak_location_min.md)
  [`peak_location_max()`](https://jameshwade.github.io/measure/dev/reference/peak_location_min.md)
  : Parameters for peak normalization
- [`peak_min_height()`](https://jameshwade.github.io/measure/dev/reference/peak_min_height.md)
  [`peak_min_distance()`](https://jameshwade.github.io/measure/dev/reference/peak_min_height.md)
  [`peak_min_prominence()`](https://jameshwade.github.io/measure/dev/reference/peak_min_height.md)
  [`peak_snr_threshold()`](https://jameshwade.github.io/measure/dev/reference/peak_min_height.md)
  [`peak_fit_r_squared()`](https://jameshwade.github.io/measure/dev/reference/peak_min_height.md)
  [`peak_fit_iterations()`](https://jameshwade.github.io/measure/dev/reference/peak_min_height.md)
  : Peak detection and deconvolution tuning parameters
- [`cwt_min_snr()`](https://jameshwade.github.io/measure/dev/reference/cwt_min_snr.md)
  [`cwt_min_ridge_length()`](https://jameshwade.github.io/measure/dev/reference/cwt_min_snr.md)
  [`cwt_gap_thresh()`](https://jameshwade.github.io/measure/dev/reference/cwt_min_snr.md)
  [`cwt_noise_window()`](https://jameshwade.github.io/measure/dev/reference/cwt_min_snr.md)
  [`cwt_noise_quantile()`](https://jameshwade.github.io/measure/dev/reference/cwt_min_snr.md)
  : CWT peak detection tuning parameters
- [`derivative_order()`](https://jameshwade.github.io/measure/dev/reference/derivative_order.md)
  [`derivative_gap()`](https://jameshwade.github.io/measure/dev/reference/derivative_order.md)
  [`derivative_segment()`](https://jameshwade.github.io/measure/dev/reference/derivative_order.md)
  : Parameters for derivative steps
- [`smooth_window()`](https://jameshwade.github.io/measure/dev/reference/smooth_window.md)
  [`smooth_sigma()`](https://jameshwade.github.io/measure/dev/reference/smooth_window.md)
  [`fourier_cutoff()`](https://jameshwade.github.io/measure/dev/reference/smooth_window.md)
  [`despike_threshold()`](https://jameshwade.github.io/measure/dev/reference/smooth_window.md)
  : Parameters for smoothing steps
- [`align_max_shift()`](https://jameshwade.github.io/measure/dev/reference/align_max_shift.md)
  [`align_segment_length()`](https://jameshwade.github.io/measure/dev/reference/align_max_shift.md)
  : Parameters for alignment steps
- [`outlier_threshold()`](https://jameshwade.github.io/measure/dev/reference/outlier_threshold.md)
  : Parameters for quality control steps
- [`bin_width()`](https://jameshwade.github.io/measure/dev/reference/bin_width.md)
  [`emsc_degree()`](https://jameshwade.github.io/measure/dev/reference/bin_width.md)
  [`osc_n_components()`](https://jameshwade.github.io/measure/dev/reference/bin_width.md)
  : Parameters for feature engineering and scatter correction

## Data

Included datasets for examples and testing

- [`meats_long`](https://jameshwade.github.io/measure/dev/reference/meats_long.md)
  : Fat, water and protein content of meat samples
- [`glucose_bioreactors`](https://jameshwade.github.io/measure/dev/reference/glucose_bioreactors.md)
  [`bioreactors_large`](https://jameshwade.github.io/measure/dev/reference/glucose_bioreactors.md)
  [`bioreactors_small`](https://jameshwade.github.io/measure/dev/reference/glucose_bioreactors.md)
  : Raman Spectra Bioreactor Data
- [`hplc_chromatograms`](https://jameshwade.github.io/measure/dev/reference/hplc_chromatograms.md)
  : Simulated HPLC Chromatography Data
- [`sec_chromatograms`](https://jameshwade.github.io/measure/dev/reference/sec_chromatograms.md)
  : Simulated SEC/GPC Chromatography Data
- [`sec_calibration`](https://jameshwade.github.io/measure/dev/reference/sec_calibration.md)
  : SEC/GPC Calibration Standards Summary
- [`maldi_spectra`](https://jameshwade.github.io/measure/dev/reference/maldi_spectra.md)
  : Simulated MALDI-TOF Mass Spectrometry Data

## Baseline Correction

Baseline correction steps and utilities

- [`step_measure_baseline_airpls()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_airpls.md)
  : Adaptive Iteratively Reweighted Penalized Least Squares Baseline
- [`step_measure_baseline_als()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_als.md)
  : Asymmetric Least Squares (ALS) Baseline Correction
- [`step_measure_baseline_arpls()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_arpls.md)
  : Asymmetrically Reweighted Penalized Least Squares Baseline
  Correction
- [`step_measure_baseline_aspls()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_aspls.md)
  : Adaptive Smoothness Penalized Least Squares Baseline
- [`step_measure_baseline_auto()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_auto.md)
  : Automatic Baseline Correction Method Selection
- [`step_measure_baseline_custom()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_custom.md)
  : Custom Baseline Correction with User-Provided Function
- [`step_measure_baseline_fastchrom()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_fastchrom.md)
  : Fast Chromatography Baseline Correction
- [`step_measure_baseline_gpc()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_gpc.md)
  **\[superseded\]** : GPC/SEC Baseline Correction
- [`step_measure_baseline_iarpls()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_iarpls.md)
  : Improved arPLS Baseline Correction (Two-Stage)
- [`step_measure_baseline_minima()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_minima.md)
  : Local Minima Interpolation Baseline Correction
- [`step_measure_baseline_morph()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_morph.md)
  : Iterative Morphological Baseline Correction
- [`step_measure_baseline_morphological()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_morphological.md)
  : Morphological Baseline Correction (Erosion/Dilation)
- [`step_measure_baseline_poly()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_poly.md)
  : Polynomial Baseline Correction
- [`step_measure_baseline_py()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_py.md)
  : Python-Based Baseline Correction via pybaselines
- [`step_measure_baseline_rf()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_rf.md)
  : Robust Fitting Baseline Correction
- [`step_measure_baseline_rolling()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_rolling.md)
  : Rolling Ball Baseline Correction
- [`step_measure_baseline_snip()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_snip.md)
  : SNIP Baseline Correction
- [`step_measure_baseline_tophat()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_tophat.md)
  : Top-Hat Morphological Baseline Correction
- [`step_measure_detrend()`](https://jameshwade.github.io/measure/dev/reference/step_measure_detrend.md)
  : Remove Trend from Measurements
- [`subtract_rf_baseline()`](https://jameshwade.github.io/measure/dev/reference/subtract_rf_baseline.md)
  : Subtract baseline using robust fitting method

## SEC/GPC Analysis

Molecular weight calculations for size exclusion chromatography

- [`step_measure_mw_averages()`](https://jameshwade.github.io/measure/dev/reference/step_measure_mw_averages.md)
  **\[superseded\]** : Calculate Molecular Weight Averages for SEC/GPC
- [`step_measure_mw_distribution()`](https://jameshwade.github.io/measure/dev/reference/step_measure_mw_distribution.md)
  **\[superseded\]** : Generate Molecular Weight Distribution Curve
- [`step_measure_mw_fractions()`](https://jameshwade.github.io/measure/dev/reference/step_measure_mw_fractions.md)
  **\[superseded\]** : Calculate Molecular Weight Fractions for SEC/GPC

## Feature Engineering

Extract features from spectral data

- [`step_measure_integrals()`](https://jameshwade.github.io/measure/dev/reference/step_measure_integrals.md)
  : Calculate Region Integrals
- [`step_measure_ratios()`](https://jameshwade.github.io/measure/dev/reference/step_measure_ratios.md)
  : Calculate Region Ratios
- [`step_measure_moments()`](https://jameshwade.github.io/measure/dev/reference/step_measure_moments.md)
  : Calculate Statistical Moments
- [`step_measure_bin()`](https://jameshwade.github.io/measure/dev/reference/step_measure_bin.md)
  : Spectral Binning

## Extended Scatter Correction

Advanced scatter correction methods

- [`step_measure_emsc()`](https://jameshwade.github.io/measure/dev/reference/step_measure_emsc.md)
  : Extended Multiplicative Scatter Correction (EMSC)
- [`step_measure_osc()`](https://jameshwade.github.io/measure/dev/reference/step_measure_osc.md)
  : Orthogonal Signal Correction (OSC)

## Data Augmentation

Training data augmentation for improved model robustness

- [`step_measure_augment_noise()`](https://jameshwade.github.io/measure/dev/reference/step_measure_augment_noise.md)
  : Add Random Noise to Measurements
- [`step_measure_augment_shift()`](https://jameshwade.github.io/measure/dev/reference/step_measure_augment_shift.md)
  : Add Random X-axis Shifts
- [`step_measure_augment_scale()`](https://jameshwade.github.io/measure/dev/reference/step_measure_augment_scale.md)
  : Random Intensity Scaling

## Drift & Batch Correction

Correct for signal drift and batch effects

- [`step_measure_drift_qc_loess()`](https://jameshwade.github.io/measure/dev/reference/step_measure_drift_qc_loess.md)
  : QC-Based Drift Correction Using LOESS
- [`step_measure_drift_linear()`](https://jameshwade.github.io/measure/dev/reference/step_measure_drift_linear.md)
  : Linear Drift Correction
- [`step_measure_drift_spline()`](https://jameshwade.github.io/measure/dev/reference/step_measure_drift_spline.md)
  : Spline-Based Drift Correction
- [`step_measure_qc_bracket()`](https://jameshwade.github.io/measure/dev/reference/step_measure_qc_bracket.md)
  : QC Bracketing Interpolation
- [`step_measure_batch_reference()`](https://jameshwade.github.io/measure/dev/reference/step_measure_batch_reference.md)
  : Reference-Based Batch Correction
- [`measure_detect_drift()`](https://jameshwade.github.io/measure/dev/reference/measure_detect_drift.md)
  : Detect Drift in Analytical Data

## Calibration & Quantitation

Calibration curves, LOD/LOQ, and quantitation

- [`measure_calibration`](https://jameshwade.github.io/measure/dev/reference/measure_calibration.md)
  [`measure_calibration-class`](https://jameshwade.github.io/measure/dev/reference/measure_calibration.md)
  : Calibration Curve Object
- [`measure_calibration_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_fit.md)
  : Fit a Calibration Curve
- [`measure_calibration_predict()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_predict.md)
  : Predict Concentrations from Calibration Curve
- [`measure_calibration_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_verify.md)
  : Verify Calibration Curve Performance
- [`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
  [`print(`*`<measure_batch_results>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
  [`summary(`*`<measure_batch_results>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
  [`tidy(`*`<measure_batch_results>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
  : Quantify a scalar chromatography batch with external or
  internal-standard calibration
- [`is_measure_batch_results()`](https://jameshwade.github.io/measure/dev/reference/is_measure_batch_results.md)
  : Test whether an object is a batch quantitation result
- [`measure_batch_lineage()`](https://jameshwade.github.io/measure/dev/reference/measure_batch_lineage.md)
  [`print(`*`<measure_batch_lineage>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_batch_lineage.md)
  [`tidy(`*`<measure_batch_lineage>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_batch_lineage.md)
  : Extract record-linked lineage from a quantified batch
- [`is_measure_batch_lineage()`](https://jameshwade.github.io/measure/dev/reference/is_measure_batch_lineage.md)
  : Test whether an object is a batch lineage summary
- [`measure_batch_integrals()`](https://jameshwade.github.io/measure/dev/reference/measure_batch_integrals.md)
  [`print(`*`<measure_batch_integrals>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_batch_integrals.md)
  [`summary(`*`<measure_batch_integrals>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_batch_integrals.md)
  [`tidy(`*`<measure_batch_integrals>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_batch_integrals.md)
  : Compute typed peak integrals across a scalar chromatography batch
- [`is_measure_batch_integrals()`](https://jameshwade.github.io/measure/dev/reference/is_measure_batch_integrals.md)
  : Test whether an object is a batch integrals result
- [`measure_reaction_metrics()`](https://jameshwade.github.io/measure/dev/reference/measure_reaction_metrics.md)
  [`print(`*`<measure_reaction_metrics>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_reaction_metrics.md)
  [`summary(`*`<measure_reaction_metrics>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_reaction_metrics.md)
  [`tidy(`*`<measure_reaction_metrics>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_reaction_metrics.md)
  : Compute reaction conversion, selectivity, and analytical yield
- [`is_measure_reaction_metrics()`](https://jameshwade.github.io/measure/dev/reference/is_measure_reaction_metrics.md)
  : Test whether an object is a reaction metrics result
- [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  [`print(`*`<measure_correspondence>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  [`summary(`*`<measure_correspondence>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  [`tidy(`*`<measure_correspondence>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  : Track features and analytes across runs with explicit correspondence
  evidence
- [`measure_correspondence_revise()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_revise.md)
  : Revise a correspondence graph under a new assignment revision
- [`measure_correspondence_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_quantify.md)
  : Calculate concentrations for a tracked compound
- [`measure_correspondence_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_peaks.md)
  : Prepare the tracked peaks of one run for separation objectives
- [`is_measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/is_measure_correspondence.md)
  : Test whether an object is a correspondence result
- [`is_measure_calibration()`](https://jameshwade.github.io/measure/dev/reference/is_measure_calibration.md)
  : Test if Object is a Calibration Curve
- [`tidy(`*`<measure_calibration>`*`)`](https://jameshwade.github.io/measure/dev/reference/tidy.measure_calibration.md)
  [`tidy(`*`<measure_calibration_verify>`*`)`](https://jameshwade.github.io/measure/dev/reference/tidy.measure_calibration.md)
  : Tidy a Calibration Curve
- [`glance(`*`<measure_calibration>`*`)`](https://jameshwade.github.io/measure/dev/reference/glance.measure_calibration.md)
  : Glance at Calibration Curve Summary
- [`augment(`*`<measure_calibration>`*`)`](https://jameshwade.github.io/measure/dev/reference/augment.measure_calibration.md)
  : Augment Calibration Data
- [`measure_lod()`](https://jameshwade.github.io/measure/dev/reference/measure_lod.md)
  : Calculate Limit of Detection (LOD)
- [`measure_loq()`](https://jameshwade.github.io/measure/dev/reference/measure_loq.md)
  : Calculate Limit of Quantitation (LOQ)
- [`measure_lod_loq()`](https://jameshwade.github.io/measure/dev/reference/measure_lod_loq.md)
  : Calculate LOD and LOQ Together
- [`tidy(`*`<measure_lod>`*`)`](https://jameshwade.github.io/measure/dev/reference/tidy.measure_lod.md)
  : Tidy LOD/LOQ Results

## Chromatography Method Development

Gradient programs, method search spaces, and traceable separation
objectives

- [`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
  [`print(`*`<measure_gradient_program>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
  [`tidy(`*`<measure_gradient_program>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
  : Define an isocratic or piecewise-linear chromatography gradient
  program
- [`as_gradient_durations()`](https://jameshwade.github.io/measure/dev/reference/as_gradient_durations.md)
  [`as_gradient_times()`](https://jameshwade.github.io/measure/dev/reference/as_gradient_durations.md)
  : Convert a gradient program between absolute-time and
  segment-duration tables
- [`is_measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/is_measure_gradient_program.md)
  : Test whether an object is a gradient program
- [`autoplot(`*`<measure_gradient_program>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_gradient_program.md)
  : Plot a chromatography gradient program
- [`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md)
  [`print(`*`<measure_method_space>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md)
  : Define a bounded chromatography method search space
- [`is_measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/is_measure_method_space.md)
  : Test whether an object is a chromatography method search space
- [`measure_method_feasibility()`](https://jameshwade.github.io/measure/dev/reference/measure_method_feasibility.md)
  [`print(`*`<measure_method_feasibility>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_method_feasibility.md)
  [`tidy(`*`<measure_method_feasibility>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_method_feasibility.md)
  : Evaluate feasibility of a gradient program against a method search
  space
- [`measure_method_domain()`](https://jameshwade.github.io/measure/dev/reference/measure_method_domain.md)
  [`measure_method_candidate()`](https://jameshwade.github.io/measure/dev/reference/measure_method_domain.md)
  : Map optimizer suggestions to feasible chromatography programs
- [`measure_method_sample()`](https://jameshwade.github.io/measure/dev/reference/measure_method_sample.md)
  [`print(`*`<measure_method_design>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_method_sample.md)
  [`tidy(`*`<measure_method_design>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_method_sample.md)
  : Reproducibly sample feasible chromatography methods from a search
  space
- [`measure_method_extend()`](https://jameshwade.github.io/measure/dev/reference/measure_method_extend.md)
  : Extend a reproducible chromatography method design
- [`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  [`measure_retention_time()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  : Predict ideal LC retention under a binary gradient
- [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  [`predict(`*`<measure_retention_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  [`print(`*`<measure_retention_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  [`summary(`*`<measure_retention_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  [`tidy(`*`<measure_retention_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  : Fit an LC retention model to scouting runs
- [`measure_retention_timing()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_timing.md)
  [`print(`*`<measure_retention_timing>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_timing.md)
  [`summary(`*`<measure_retention_timing>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_timing.md)
  [`tidy(`*`<measure_retention_timing>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_timing.md)
  : Compare LC timing assumptions across scouting programs
- [`measure_retention_clock_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_clock_fit.md)
  [`print(`*`<measure_retention_clock_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_clock_fit.md)
  [`summary(`*`<measure_retention_clock_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_clock_fit.md)
  [`tidy(`*`<measure_retention_clock_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_clock_fit.md)
  : Fit the LC clock along with retention
- [`measure_retention_width_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_width_fit.md)
  [`predict(`*`<measure_retention_width_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_width_fit.md)
  [`tidy(`*`<measure_retention_width_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_width_fit.md)
  [`summary(`*`<measure_retention_width_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_width_fit.md)
  [`print(`*`<measure_retention_width_fit>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_retention_width_fit.md)
  : Fit peak widths for LC retention predictions
- [`measure_predict_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_predict_separation.md)
  : Which peaks will be hardest to separate on a new LC gradient?
- [`measure_separation_probability()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_probability.md)
  : How likely is a gradient to separate every peak?
- [`measure_retention_track()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_track.md)
  : Prepare one correspondence track for retention-model fitting
- [`measure_retention_index()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_index.md)
  : Calculate Chromatographic Retention Indices (Kovats & Van den
  Dool-Kratz)
- [`step_measure_retention_index()`](https://jameshwade.github.io/measure/dev/reference/step_measure_retention_index.md)
  : Annotate Detected Peaks with Retention Indices
- [`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
  [`print(`*`<measure_separation_objectives>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
  [`summary(`*`<measure_separation_objectives>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
  [`tidy(`*`<measure_separation_objectives>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
  : Evaluate traceable chromatography separation objectives
- [`is_measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/is_measure_separation_objectives.md)
  : Test whether an object is a separation objectives result

## Precision & Accuracy

Method validation for precision and accuracy

- [`measure_repeatability()`](https://jameshwade.github.io/measure/dev/reference/measure_repeatability.md)
  : Repeatability (Within-Run Precision)
- [`measure_intermediate_precision()`](https://jameshwade.github.io/measure/dev/reference/measure_intermediate_precision.md)
  : Intermediate Precision (Between-Run Precision)
- [`measure_reproducibility()`](https://jameshwade.github.io/measure/dev/reference/measure_reproducibility.md)
  : Reproducibility (Between-Lab Precision)
- [`measure_gage_rr()`](https://jameshwade.github.io/measure/dev/reference/measure_gage_rr.md)
  : Gage R&R (Measurement System Analysis)
- [`measure_accuracy()`](https://jameshwade.github.io/measure/dev/reference/measure_accuracy.md)
  : Accuracy Assessment
- [`measure_linearity()`](https://jameshwade.github.io/measure/dev/reference/measure_linearity.md)
  : Linearity Assessment
- [`measure_carryover()`](https://jameshwade.github.io/measure/dev/reference/measure_carryover.md)
  : Carryover Assessment

## Uncertainty

ISO GUM uncertainty budgets

- [`measure_uncertainty_budget()`](https://jameshwade.github.io/measure/dev/reference/measure_uncertainty_budget.md)
  : Create an Uncertainty Budget
- [`measure_uncertainty()`](https://jameshwade.github.io/measure/dev/reference/measure_uncertainty.md)
  : Quick Uncertainty Calculation
- [`uncertainty_component()`](https://jameshwade.github.io/measure/dev/reference/uncertainty_component.md)
  : Create an Uncertainty Component
- [`uncertainty_type_a()`](https://jameshwade.github.io/measure/dev/reference/uncertainty_type_a.md)
  : Create Type A Uncertainty from Repeated Measurements
- [`uncertainty_type_b_rectangular()`](https://jameshwade.github.io/measure/dev/reference/uncertainty_type_b_rectangular.md)
  : Create Type B Uncertainty from Rectangular Distribution
- [`uncertainty_type_b_expanded()`](https://jameshwade.github.io/measure/dev/reference/uncertainty_type_b_expanded.md)
  : Create Type B Uncertainty from Expanded Uncertainty
- [`tidy(`*`<measure_uncertainty_budget>`*`)`](https://jameshwade.github.io/measure/dev/reference/tidy.measure_uncertainty_budget.md)
  : Tidy an Uncertainty Budget

## Control Charts & QC

Statistical process control and system suitability

- [`measure_control_limits()`](https://jameshwade.github.io/measure/dev/reference/measure_control_limits.md)
  : Calculate Control Limits
- [`measure_control_chart()`](https://jameshwade.github.io/measure/dev/reference/measure_control_chart.md)
  : Generate Control Chart
- [`measure_system_suitability()`](https://jameshwade.github.io/measure/dev/reference/measure_system_suitability.md)
  : System Suitability Check
- [`measure_peak_sst()`](https://jameshwade.github.io/measure/dev/reference/measure_peak_sst.md)
  : Compute Compendial Chromatographic Peak System Suitability Metrics

## Method Comparison

Compare analytical methods using Bland-Altman, Deming, and
Passing-Bablok

- [`measure_bland_altman()`](https://jameshwade.github.io/measure/dev/reference/measure_bland_altman.md)
  : Bland-Altman Method Comparison
- [`measure_deming_regression()`](https://jameshwade.github.io/measure/dev/reference/measure_deming_regression.md)
  : Deming Regression for Method Comparison
- [`measure_passing_bablok()`](https://jameshwade.github.io/measure/dev/reference/measure_passing_bablok.md)
  : Passing-Bablok Regression for Method Comparison
- [`measure_proficiency_score()`](https://jameshwade.github.io/measure/dev/reference/measure_proficiency_score.md)
  : Proficiency Testing Scores

## Matrix Effects & Sample Prep

Matrix effect quantification, standard addition, and sample prep QC

- [`measure_matrix_effect()`](https://jameshwade.github.io/measure/dev/reference/measure_matrix_effect.md)
  : Matrix Effect Analysis
- [`step_measure_standard_addition()`](https://jameshwade.github.io/measure/dev/reference/step_measure_standard_addition.md)
  : Standard Addition Correction
- [`step_measure_dilution_correct()`](https://jameshwade.github.io/measure/dev/reference/step_measure_dilution_correct.md)
  : Dilution Factor Correction
- [`step_measure_surrogate_recovery()`](https://jameshwade.github.io/measure/dev/reference/step_measure_surrogate_recovery.md)
  : Surrogate/Internal Standard Recovery

## Criteria & Assessment

Acceptance criteria and pass/fail evaluation

- [`criterion()`](https://jameshwade.github.io/measure/dev/reference/criterion.md)
  : Create an Acceptance Criterion
- [`measure_criteria()`](https://jameshwade.github.io/measure/dev/reference/measure_criteria.md)
  : Create a Set of Acceptance Criteria
- [`measure_assess()`](https://jameshwade.github.io/measure/dev/reference/measure_assess.md)
  : Assess Data Against Acceptance Criteria
- [`all_pass()`](https://jameshwade.github.io/measure/dev/reference/all_pass.md)
  : Check if All Criteria Pass
- [`get_failures()`](https://jameshwade.github.io/measure/dev/reference/get_failures.md)
  : Extract Failed Criteria
- [`criteria_bioanalytical()`](https://jameshwade.github.io/measure/dev/reference/criteria_presets.md)
  [`criteria_ich_q2()`](https://jameshwade.github.io/measure/dev/reference/criteria_presets.md)
  [`criteria_bland_altman()`](https://jameshwade.github.io/measure/dev/reference/criteria_presets.md)
  [`criteria_method_comparison()`](https://jameshwade.github.io/measure/dev/reference/criteria_presets.md)
  [`criteria_proficiency_testing()`](https://jameshwade.github.io/measure/dev/reference/criteria_presets.md)
  [`criteria_matrix_effects()`](https://jameshwade.github.io/measure/dev/reference/criteria_presets.md)
  [`criteria_surrogate_recovery()`](https://jameshwade.github.io/measure/dev/reference/criteria_presets.md)
  : Preset Acceptance Criteria

## Metadata Validation

Validate analytical metadata columns

- [`measure_validate_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_validate_metadata.md)
  : Validate Analytical Metadata
- [`measure_standardize_sample_type()`](https://jameshwade.github.io/measure/dev/reference/measure_standardize_sample_type.md)
  : Standardize Sample Type Values
- [`measure_sample_types`](https://jameshwade.github.io/measure/dev/reference/measure_sample_types.md)
  : Canonical Sample Types

## Multi-Way Analysis

PARAFAC, Tucker, and MCR-ALS decomposition for multi-dimensional data

- [`step_measure_parafac()`](https://jameshwade.github.io/measure/dev/reference/step_measure_parafac.md)
  : PARAFAC Decomposition for Multi-Dimensional Data
- [`step_measure_tucker()`](https://jameshwade.github.io/measure/dev/reference/step_measure_tucker.md)
  : Tucker Decomposition for Multi-Dimensional Data
- [`step_measure_mcr_als()`](https://jameshwade.github.io/measure/dev/reference/step_measure_mcr_als.md)
  : MCR-ALS Decomposition for Multi-Dimensional Data

## Multi-Dimensional Data

Support for 2D and higher-dimensional measurement data (LC-DAD, EEM, 2D
NMR)

- [`new_measure_nd_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_measure_nd_tbl.md)
  : Create a new n-dimensional measure tibble
- [`new_measure_nd_list()`](https://jameshwade.github.io/measure/dev/reference/new_measure_nd_list.md)
  : Create a new n-dimensional measure list
- [`is_measure_nd_tbl()`](https://jameshwade.github.io/measure/dev/reference/is_measure_nd_tbl.md)
  : Test if object is an n-dimensional measure tibble
- [`is_measure_nd_list()`](https://jameshwade.github.io/measure/dev/reference/is_measure_nd_list.md)
  : Test if object is an n-dimensional measure list
- [`measure_ndim()`](https://jameshwade.github.io/measure/dev/reference/measure_ndim.md)
  : Get the number of dimensions of a measurement
- [`measure_dim_names()`](https://jameshwade.github.io/measure/dev/reference/measure_dim_names.md)
  : Get dimension names of an n-dimensional measurement
- [`measure_dim_units()`](https://jameshwade.github.io/measure/dev/reference/measure_dim_units.md)
  : Get dimension units of an n-dimensional measurement
- [`measure_is_regular()`](https://jameshwade.github.io/measure/dev/reference/measure_is_regular.md)
  : Check if an n-dimensional measurement has a regular grid
- [`measure_grid_info()`](https://jameshwade.github.io/measure/dev/reference/measure_grid_info.md)
  : Get grid information for an n-dimensional measurement
- [`write_measure_nd()`](https://jameshwade.github.io/measure/dev/reference/measure-nd-bundle.md)
  [`read_measure_nd()`](https://jameshwade.github.io/measure/dev/reference/measure-nd-bundle.md)
  : Read and write native n-dimensional measurement bundles
- [`measure_apply()`](https://jameshwade.github.io/measure/dev/reference/measure_apply.md)
  : Apply a function to measurement data along dimensions
- [`measure_unfold()`](https://jameshwade.github.io/measure/dev/reference/measure_unfold.md)
  : Unfold n-dimensional measurement to 1D
- [`measure_fold()`](https://jameshwade.github.io/measure/dev/reference/measure_fold.md)
  : Fold 1D measurement back to n-dimensional
- [`measure_slice()`](https://jameshwade.github.io/measure/dev/reference/measure_slice.md)
  : Extract slices from n-dimensional measurement
- [`measure_project()`](https://jameshwade.github.io/measure/dev/reference/measure_project.md)
  : Project n-dimensional measurement by aggregating across dimensions
- [`find_measure_nd_cols()`](https://jameshwade.github.io/measure/dev/reference/find_measure_nd_cols.md)
  : Find n-dimensional measure columns in a data frame
- [`get_measure_col_ndim()`](https://jameshwade.github.io/measure/dev/reference/get_measure_col_ndim.md)
  : Get the dimensionality of a measure column

## Analytical Records

Explicit identities and metadata for independent measurement curves

- [`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
  [`print(`*`<measure_record>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
  : Create and validate an analytical measurement record

- [`is_measure_record()`](https://jameshwade.github.io/measure/dev/reference/is_measure_record.md)
  : Test whether an object is a measurement record

- [`validate_measure_record()`](https://jameshwade.github.io/measure/dev/reference/validate_measure_record.md)
  : Validate a measurement record

- [`measure_record_curves()`](https://jameshwade.github.io/measure/dev/reference/measure_record_curves.md)
  : Extract a provenance-linked curve table from a measurement record

- [`measure_record_from_long()`](https://jameshwade.github.io/measure/dev/reference/measure_record_from_long.md)
  : Import a measurement record from a long table

- [`measure_read_folder()`](https://jameshwade.github.io/measure/dev/reference/measure_read_folder.md)
  : Read every run in a folder

- [`measure_file_format()`](https://jameshwade.github.io/measure/dev/reference/measure_file_format.md)
  : Choose the reader for a JCAMP-DX or vendor file

- [`measure_read_chromatogram()`](https://jameshwade.github.io/measure/dev/reference/measure_read_chromatogram.md)
  : Read a chromatogram from a vendor file

- [`measure_read_delim()`](https://jameshwade.github.io/measure/dev/reference/measure_read_delim.md)
  : Read chromatograms or spectra from a delimited text export

- [`measure_read_omnisec()`](https://jameshwade.github.io/measure/dev/reference/measure_read_omnisec.md)
  [`measure_omnisec_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_read_omnisec.md)
  : Read an OmniSEC text export

- [`measure_import_problems()`](https://jameshwade.github.io/measure/dev/reference/measure_import_problems.md)
  : List files that a folder import skipped

- [`measure_record_table()`](https://jameshwade.github.io/measure/dev/reference/measure_record_table.md)
  : Arrange a record as one row per injection

- [`measure_read_jcamp()`](https://jameshwade.github.io/measure/dev/reference/measure_read_jcamp.md)
  [`measure_jcamp_headers()`](https://jameshwade.github.io/measure/dev/reference/measure_read_jcamp.md)
  : Read a continuous 1D JCAMP-DX spectrum

- [`measure_write_jcamp()`](https://jameshwade.github.io/measure/dev/reference/measure_write_jcamp.md)
  : Write one measurement-record curve as a JCAMP-DX IR spectrum

- [`measure_read_bruker_acqus()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_acqus.md)
  [`print(`*`<measure_bruker_acqus>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_acqus.md)
  :

  Read a Bruker 1D acquisition parameter file (`acqus`)

- [`measure_read_bruker_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_fid.md)
  :

  Read a raw Bruker 1D complex NMR FID into a `measure_record`

- [`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)
  [`print(`*`<measure_nmr_fid_result>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)
  [`tidy(`*`<measure_nmr_fid_result>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)
  : Replayably process a raw 1D complex NMR FID into a referenced
  spectrum

- [`measure_nmr_solvent_shifts()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_solvent_shifts.md)
  : Standard NMR residual solvent and TMS chemical-shift reference table

- [`measure_reference_nmr()`](https://jameshwade.github.io/measure/dev/reference/measure_reference_nmr.md)
  : Rigidly reference a 1D FT-NMR chemical-shift axis

- [`measure_nmr_extract_multiplets()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_extract_multiplets.md)
  : Extract FT-NMR multiplets, scalar J-couplings, and quantitative
  integrals

- [`measure_nmr_2d_spec()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_spec.md)
  [`print(`*`<measure_nmr_2d_spec>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_spec.md)
  : Declare conventions for a routine 2D NMR correlation plane

- [`measure_read_bruker_2d()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_2d.md)
  [`print(`*`<measure_nmr_2d>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_2d.md)
  :

  Read a processed Bruker 2D NMR plane into `measure_acquisition` and
  `measure_nd_tbl`

- [`measure_nmr_2d_slice()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_slice.md)
  :

  Extract a bounded 2D ppm window from a `measure_nmr_2d` plane

- [`measure_nmr_2d_projections()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_projections.md)
  :

  Compute 1D F2 and F1 projections from a `measure_nmr_2d` plane

- [`measure_nmr_2d_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_peaks.md)
  : Pick 2D NMR cross-peaks with sign classification, 1D linkage, and
  artifact flags

- [`measure_export_nmr_evidence()`](https://jameshwade.github.io/measure/dev/reference/measure_export_nmr_evidence.md)
  [`print(`*`<measure_nmr_evidence_bundle>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_export_nmr_evidence.md)
  :

  Export a digest-pinned NMR evidence bundle for `measure-service`

- [`read_measure_record_delim()`](https://jameshwade.github.io/measure/dev/reference/read_measure_record_delim.md)
  : Read one CSV or TSV file into a measurement record

- [`write_measure_record()`](https://jameshwade.github.io/measure/dev/reference/record-bundle.md)
  [`read_measure_record()`](https://jameshwade.github.io/measure/dev/reference/record-bundle.md)
  : Read and write native measurement record bundles

## Vocabulary Annotations

Published analytical vocabulary annotations for records and results

- [`measure_vocabularies()`](https://jameshwade.github.io/measure/dev/reference/measure_vocabularies.md)
  : List supported analytical vocabularies
- [`register_measure_vocabulary()`](https://jameshwade.github.io/measure/dev/reference/register_measure_vocabulary.md)
  : Register an analytical vocabulary
- [`measure_role_vocabulary_map()`](https://jameshwade.github.io/measure/dev/reference/measure_role_vocabulary_map.md)
  : Map core sample roles to published vocabulary terms
- [`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md)
  [`print(`*`<measure_term>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_term.md)
  : Construct a validated vocabulary term
- [`is_measure_term()`](https://jameshwade.github.io/measure/dev/reference/is_measure_term.md)
  : Test whether an object is a vocabulary term
- [`measure_annotations()`](https://jameshwade.github.io/measure/dev/reference/measure_annotations.md)
  [`print(`*`<measure_annotations>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_annotations.md)
  : Retrieve or construct vocabulary annotations
- [`is_measure_annotations()`](https://jameshwade.github.io/measure/dev/reference/is_measure_annotations.md)
  : Test whether an object is a vocabulary annotation table
- [`validate_measure_annotations()`](https://jameshwade.github.io/measure/dev/reference/validate_measure_annotations.md)
  : Validate a vocabulary annotation table
- [`measure_annotate()`](https://jameshwade.github.io/measure/dev/reference/measure_annotate.md)
  : Annotate a measurement object with published vocabulary terms

## External Parser Conformance

Parser declarations and bundle conformance checks for external producers

- [`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md)
  [`print(`*`<measure_parser_declaration>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md)
  : Declare an external parser for a native measurement bundle
- [`is_measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/is_measure_parser_declaration.md)
  : Test whether an object is a parser declaration
- [`validate_measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/validate_measure_parser_declaration.md)
  : Validate a parser declaration
- [`measure_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md)
  [`measure_set_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md)
  : Retrieve or attach a parser declaration
- [`tidy(`*`<measure_parser_declaration>`*`)`](https://jameshwade.github.io/measure/dev/reference/tidy.measure_parser_declaration.md)
  : Tidy a parser declaration
- [`check_measure_bundle()`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md)
  [`print(`*`<measure_bundle_check>`*`)`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md)
  [`summary(`*`<measure_bundle_check>`*`)`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md)
  : Check a native measurement bundle for structural conformance
- [`is_measure_bundle_check()`](https://jameshwade.github.io/measure/dev/reference/is_measure_bundle_check.md)
  : Test whether an object is a bundle conformance check result
- [`tidy(`*`<measure_bundle_check>`*`)`](https://jameshwade.github.io/measure/dev/reference/tidy.measure_bundle_check.md)
  : Tidy a bundle conformance check result
- [`measure_bundle_checker_script()`](https://jameshwade.github.io/measure/dev/reference/measure_bundle_checker_script.md)
  : Locate the command-line bundle conformance script

## Acquisition Records

Identity-linked raw MS scans and two-dimensional arrays

- [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
  [`print(`*`<measure_acquisition>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
  [`summary(`*`<measure_acquisition>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
  : Create a bounded mass-spectrometry and array acquisition

- [`is_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/is_measure_acquisition.md)
  : Test whether an object is a measurement acquisition

- [`validate_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/validate_measure_acquisition.md)
  : Validate a measurement acquisition

- [`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md)
  [`print(`*`<measure_ms_metadata>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md)
  : Create MS stream context and MS/MS precursor metadata

- [`is_measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/is_measure_ms_metadata.md)
  : Test whether an object is MS acquisition metadata

- [`validate_measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/validate_measure_ms_metadata.md)
  : Validate MS acquisition metadata

- [`measure_get_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_get_ms_metadata.md)
  [`measure_set_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_get_ms_metadata.md)
  : Retrieve or attach MS metadata on an acquisition

- [`tidy(`*`<measure_ms_metadata>`*`)`](https://jameshwade.github.io/measure/dev/reference/tidy.measure_ms_metadata.md)
  : Tidy MS acquisition metadata

- [`measure_ms_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_trace.md)
  : Extract a centroid total-ion or selected-ion trace

- [`measure_read_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_read_mzml.md)
  : Import an MS run from mzML

- [`measure_write_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_write_mzml.md)
  : Write a centroid MS1 stream to mzML

- [`measure_read_andi_ms()`](https://jameshwade.github.io/measure/dev/reference/measure_read_andi_ms.md)
  :

  Import an MS run from an ANDI-MS NetCDF-3 (`.cdf`) file

- [`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md)
  : Review candidate ion signals in a retention window

- [`measure_ms_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_separation.md)
  : Evaluate chromatographic separation of targeted MS1 signals

- [`measure_ms_coherence()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_coherence.md)
  : Compare targeted MS1 ion traces with a chosen peak

- [`measure_ms_match_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_match_peaks.md)
  : Match ion peaks to the peaks of another detector

- [`write_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure-acquisition-bundle.md)
  [`read_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure-acquisition-bundle.md)
  : Read and write native measurement acquisition bundles

## Utilities

Helper functions and utilities

- [`new_measure_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_measure_tbl.md)
  : Create a new measure tibble
- [`new_measure_list()`](https://jameshwade.github.io/measure/dev/reference/new_measure_list.md)
  : Create a new measure list
- [`is_measure_tbl()`](https://jameshwade.github.io/measure/dev/reference/is_measure_tbl.md)
  : Test if object is a measure tibble
- [`is_measure_list()`](https://jameshwade.github.io/measure/dev/reference/is_measure_list.md)
  : Test if object is a measure list
- [`measure_value_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_value_metadata.md)
  : Get measurement value metadata
- [`set_measure_value_metadata()`](https://jameshwade.github.io/measure/dev/reference/set_measure_value_metadata.md)
  : Set measurement value metadata
- [`find_measure_cols()`](https://jameshwade.github.io/measure/dev/reference/find_measure_cols.md)
  : Find measure columns in a data frame
- [`has_measure_col()`](https://jameshwade.github.io/measure/dev/reference/has_measure_col.md)
  : Check if data frame has measure column(s)
- [`required_pkgs(`*`<step_measure_align_dtw>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_align_ptw>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_augment_noise>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_augment_shift>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_augment_scale>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_integrals>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_ratios>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_moments>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_bin>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_mw_averages>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_mw_fractions>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_mw_distribution>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_resample>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_savitzky_golay>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_emsc>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_osc>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  [`required_pkgs(`*`<step_measure_smooth_wavelet>`*`)`](https://jameshwade.github.io/measure/dev/reference/required_pkgs.recipe.md)
  : Set package dependencies

## Technique Pack Registry

Registration, applicability metadata, and discovery for technique packs

- [`measure_packs()`](https://jameshwade.github.io/measure/dev/reference/measure_packs.md)
  : List Registered Technique Packs
- [`measure_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_steps.md)
  : List Available Steps
- [`register_measure_pack()`](https://jameshwade.github.io/measure/dev/reference/register_measure_pack.md)
  : Register a Technique Pack
- [`register_measure_step()`](https://jameshwade.github.io/measure/dev/reference/register_measure_step.md)
  : Register a Step from a Technique Pack
- [`measure_step_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_step_applicability.md)
  : Declare applicability metadata for a registered step
- [`measure_pack_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_pack_applicability.md)
  : Declare applicability metadata for a registered technique pack
- [`measure_applicable_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md)
  [`print(`*`<measure_applicability_tbl>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md)
  [`summary(`*`<measure_applicability_tbl>`*`)`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md)
  : Determine which registered steps apply to a dataset
- [`measure_applicable_packs()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_packs.md)
  : Determine which registered technique packs apply to a dataset

## Exploration & Analysis

Interactive exploration and summary functions for prototyping

- [`measure_map()`](https://jameshwade.github.io/measure/dev/reference/measure_map.md)
  : Apply a Function to Each Sample's Measurements
- [`measure_map_safely()`](https://jameshwade.github.io/measure/dev/reference/measure_map_safely.md)
  : Apply a Function Safely to Each Sample's Measurements
- [`measure_summarize()`](https://jameshwade.github.io/measure/dev/reference/measure_summarize.md)
  : Summarize Measurements Across Samples

## Data Organization

Column detection and role assignment helpers

- [`measure_identify_columns()`](https://jameshwade.github.io/measure/dev/reference/measure_identify_columns.md)
  : Identify Column Types in Analytical Data
- [`measure_column_summary()`](https://jameshwade.github.io/measure/dev/reference/measure_column_summary.md)
  : Get Column Summary by Type
- [`measure_column_patterns`](https://jameshwade.github.io/measure/dev/reference/measure_column_patterns.md)
  : Common column naming patterns for analytical data
- [`set_measure_roles()`](https://jameshwade.github.io/measure/dev/reference/set_measure_roles.md)
  : Set Measure Roles in a Recipe
- [`check_measure_recipe()`](https://jameshwade.github.io/measure/dev/reference/check_measure_recipe.md)
  : Check Measure Recipe Structure

## Axis Validation

Axis semantics and data quality validation

- [`validate_measure()`](https://jameshwade.github.io/measure/dev/reference/validate_measure.md)
  : Validate measure data
- [`measure_axis_info()`](https://jameshwade.github.io/measure/dev/reference/measure_axis_info.md)
  : Get axis information from measure data
- [`infer_axis_type()`](https://jameshwade.github.io/measure/dev/reference/infer_axis_type.md)
  : Infer axis type from location values
- [`check_axis_consistency()`](https://jameshwade.github.io/measure/dev/reference/check_axis_consistency.md)
  : Check axis consistency across samples
- [`measure_quality_summary()`](https://jameshwade.github.io/measure/dev/reference/measure_quality_summary.md)
  : Summarize measure data quality

## Validation Reporting

Generate reproducible analytical method validation reports

- [`measure_validation_report()`](https://jameshwade.github.io/measure/dev/reference/measure_validation_report.md)
  : Create an Analytical Method Validation Report
- [`render_validation_report()`](https://jameshwade.github.io/measure/dev/reference/render_validation_report.md)
  : Render a Validation Report to Document Format
- [`has_validation_section()`](https://jameshwade.github.io/measure/dev/reference/has_validation_section.md)
  : Check if validation report has a section
- [`get_validation_section()`](https://jameshwade.github.io/measure/dev/reference/get_validation_section.md)
  : Get validation section data
- [`add_validation_section()`](https://jameshwade.github.io/measure/dev/reference/add_validation_section.md)
  : Add or update a validation section
- [`print(`*`<measure_validation_report>`*`)`](https://jameshwade.github.io/measure/dev/reference/print.measure_validation_report.md)
  : Print a Validation Report
- [`summary(`*`<measure_validation_report>`*`)`](https://jameshwade.github.io/measure/dev/reference/summary.measure_validation_report.md)
  : Summarize a Validation Report
- [`tidy(`*`<measure_validation_report>`*`)`](https://jameshwade.github.io/measure/dev/reference/tidy.measure_validation_report.md)
  : Tidy a Validation Report

## Visualization & Diagnostics

Plotting and diagnostic functions for measure data

- [`autoplot(`*`<measure_tbl>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot-measure.md)
  [`autoplot(`*`<measure_list>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot-measure.md)
  [`autoplot(`*`<recipe>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot-measure.md)
  : Autoplot Methods for Measure Objects
- [`autoplot(`*`<measure_batch_results>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_batch_results.md)
  : Plot a quantified chromatography batch
- [`autoplot(`*`<measure_bland_altman>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_bland_altman.md)
  : Plot Bland-Altman Analysis
- [`autoplot(`*`<measure_calibration>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_calibration.md)
  : Plot Calibration Curve Diagnostics
- [`autoplot(`*`<measure_control_chart>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_control_chart.md)
  : Plot Control Chart
- [`autoplot(`*`<measure_dad_deconvolution>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_deconvolution.md)
  : Plot a DAD decomposition
- [`autoplot(`*`<measure_dad_peaks>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_peaks.md)
  : Plot the peak windows of a DAD run
- [`autoplot(`*`<measure_dad_run>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md)
  [`autoplot(`*`<measure_dad_batch>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md)
  : Plot a processed DAD run or batch
- [`autoplot(`*`<measure_dad_signal>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_signal.md)
  : Plot a prepared DAD run
- [`autoplot(`*`<measure_deming_regression>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_deming_regression.md)
  [`autoplot(`*`<measure_passing_bablok>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_deming_regression.md)
  : Plot Method Comparison Regression
- [`autoplot(`*`<measure_gradient_program>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_gradient_program.md)
  : Plot a chromatography gradient program
- [`autoplot(`*`<measure_linearity>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_linearity.md)
  : Plot Linearity Assessment Results
- [`autoplot(`*`<measure_matrix_effect>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_matrix_effect.md)
  : Plot Matrix Effects
- [`autoplot(`*`<measure_proficiency_score>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_proficiency_score.md)
  : Plot Proficiency Test Scores
- [`autoplot(`*`<measure_results>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_results.md)
  : Plot processed measurement results
- [`autoplot(`*`<measure_uncertainty_budget>`*`)`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_uncertainty_budget.md)
  : Plot Uncertainty Budget
- [`fortify(`*`<measure_tbl>`*`)`](https://jameshwade.github.io/measure/dev/reference/fortify-measure.md)
  [`fortify(`*`<measure_list>`*`)`](https://jameshwade.github.io/measure/dev/reference/fortify-measure.md)
  : Convert Measure Objects to Data Frames for Plotting
- [`fortify(`*`<measure_calibration>`*`)`](https://jameshwade.github.io/measure/dev/reference/fortify.measure_calibration.md)
  : Extract Calibration Curve Data
- [`plot_measure_comparison()`](https://jameshwade.github.io/measure/dev/reference/plot_measure_comparison.md)
  : Compare Multiple Preprocessing Recipes
- [`measure_plot_summary()`](https://jameshwade.github.io/measure/dev/reference/measure_plot_summary.md)
  : Plot Summary Statistics for Measure Data
