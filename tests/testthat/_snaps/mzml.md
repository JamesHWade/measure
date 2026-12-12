# mzML rejects mixed modes, invalid declarations and malformed files

    Code
      replace_first("MS:1000130", "MS:1000129")
    Condition
      Error in `.mzml_run()`:
      ! All spectra must share one time unit and polarity.

---

    Code
      replace_first("UO:0000010", "UO:0000031")
    Condition
      Error in `.mzml_run()`:
      ! All spectra must share one time unit and polarity.

---

    Code
      replace_first("MS:1000511", "MS:1000128")
    Condition
      Error in `FUN()`:
      ! Cannot read spectrum "scan=11".
      Caused by error in `.mzml_spectrum()`:
      ! Expected a centroid spectrum with MS level 1.

---

    Code
      replace_first("value=\"1\"", "value=\"2\"")
    Condition
      Error in `FUN()`:
      ! Cannot read spectrum "scan=11".
      Caused by error in `.mzml_spectrum()`:
      ! Expected a centroid spectrum with MS level 1.

---

    Code
      replace_first("index=\"0\"", "index=\"1\"")
    Condition
      Error in `.mzml_run()`:
      ! Spectrum indices must start at zero and follow file order.

---

    Code
      replace_first("scan=12", "scan=11")
    Condition
      Error in `.mzml_run()`:
      ! Each spectrum must have a unique, nonblank ID.

---

    Code
      replace_first("count=\"5\"", "count=\"4\"")
    Condition
      Error in `.mzml_run()`:
      ! A nonempty mzML spectrum list with a matching count is required.

---

    Code
      replace_first("value=\"0\"", "value=\"NaN\"")
    Condition
      Error in `FUN()`:
      ! Cannot read spectrum "scan=11".
      Caused by error in `.mzml_spectrum()`:
      ! Expected a finite nonnegative scan start time.

---

    Code
      replace_first("<scan>", "<scan><referenceableParamGroupRef ref=\"missing\"/>")
    Condition
      Error in `.mzml_run()`:
      ! Unsupported mzML element referenceableParamGroupRef.

---

    Code
      replace_first("<mzML ", "<!DOCTYPE mzML><mzML ")
    Condition
      Error in `.mzml_run()`:
      ! mzML files with NUL bytes or document type declarations are unsupported.

---

    Code
      replace_first("version=\"1.1.0\"", "version=\"1.0.0\"")
    Condition
      Error in `.mzml_run()`:
      ! Only unindexed mzML version 1.1.0 is supported.

