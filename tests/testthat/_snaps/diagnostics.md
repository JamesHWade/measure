# autoplot.recipe shows processed spectra when it has no original data

    Code
      p <- autoplot(rec, n_samples = 5)
    Message
      Showing processed spectra only.
      i A prepped recipe does not keep the original spectra. Supply them as `data` to add a Before panel.

# autoplot.recipe warns when a step makes the plotted column

    Code
      p <- autoplot(rec, data = two)
    Condition
      Warning:
      Showing processed spectra only.
      i ratio_first_other could not be matched to spectra in `data`.

