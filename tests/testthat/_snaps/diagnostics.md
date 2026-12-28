# autoplot.recipe shows processed spectra when raw columns are unavailable

    Code
      p <- autoplot(rec, n_samples = 5)
    Condition
      Warning:
      Could not extract 'before' data for comparison.
      i Showing processed data only.
      x Required column not found in data: transmittance i These columns were expected from recipe preparation. x Ensure new_data has the same structure as training data.

