# printing puts the status first and marks unusable numbers

    Code
      dad_fit(dad_pair())
    Output
      <measure_dad_deconvolution>
        Status:      resolved
                     components separated, and the count is supported
        Engine:      native <version>, parametric (gaussian)
        Components:  2 shown; the data support 2
        Fit:         residual 1 times the noise, R2 0.99994 (not proof of purity)
        Notes:
        * saturation_not_assessed: Saturation is not assessed for any readings
      # A tibble: 2 x 8
        component_id apex_time response_wavelength height  area area_low area_high
        <chr>            <dbl>               <dbl>  <dbl> <dbl>    <dbl>     <dbl>
      1 C1                3.00                 248  0.990 0.248    0.248     0.249
      2 C2                3.30                 292  0.594 0.149    0.148     0.149
      # i 1 more variable: area_se <dbl>
        Components are terms in a model, not identified compounds.

---

    Code
      dad_fit(dad_pair(same = TRUE))
    Output
      <measure_dad_deconvolution>
        Status:      ambiguous_count
                     UNRESOLVED: the number of components is ambiguous
        Engine:      native <version>, parametric (gaussian)
        Components:  1 shown; the data support 1 or 2
        Fit:         residual 41.7 times the noise, R2 0.91276 (not proof of purity)
        Problems:
        * count_not_settled: The peak shape calls for 2 components, but the
          spectra show only 1. Extra components could share a spectrum, or one
          peak could have another shape.
        * area_uncertain: Twice the standard error of the area of C1 is up to
          14%.
        * signal_left_over: The residual is 41.7 times the noise, so the
          components shown do not explain all of the signal.
        Notes:
        * saturation_not_assessed: Saturation is not assessed for any readings
        Counts compared:
      # A tibble: 3 x 6
        n_components supported converged r_squared noise_ratio max_spectral_cosine
               <int> <lgl>     <lgl>         <dbl>       <dbl>               <dbl>
      1            1 TRUE      TRUE          0.913       41.7               NA    
      2            2 TRUE      TRUE          1.000        1.01               1.000
      3            3 FALSE     TRUE          1.000        1.00               1.000
        These component values are not usable as results:
      # A tibble: 1 x 8
        component_id apex_time response_wavelength height  area area_low area_high
        <chr>            <dbl>               <dbl>  <dbl> <dbl>    <dbl>     <dbl>
      1 C1                3.09                 248  0.821 0.410    0.410     0.410
      # i 1 more variable: area_se <dbl>
        Components are terms in a model, not identified compounds.

