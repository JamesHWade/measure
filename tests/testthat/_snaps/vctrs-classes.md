# measure_tbl and measure_nd_tbl use pillar tbl_sum headers

    Code
      print(mt)
    Output
      # A measure_tbl: 3 x 2
        location value
           <int> <dbl>
      1        1   0.1
      2        2   0.5
      3        3   0.2

---

    Code
      print(m2d)
    Output
      # A measure_nd_tbl: 2 x 3
      # Dimensions:       time x wavelength
        location_1 location_2 value
             <dbl>      <dbl> <dbl>
      1          1         10   0.1
      2          2         20   0.2

