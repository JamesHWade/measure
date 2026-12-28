# acqus preserves repeated keys and hashes the original bytes

    Code
      measure_read_bruker_acqus(path, length(bytes) - 1)
    Condition
      Error in `measure_read_bruker_acqus()`:
      ! File exceeds `max_bytes` while reading.

---

    Code
      measure_read_bruker_acqus(path)
    Condition
      Error in `measure_read_bruker_acqus()`:
      ! Bruker 'acqus' file contains a NUL byte.

# 2D processing uses first values and keeps each parameter digest

    Code
      read_plane()
    Condition
      Error in `measure_read_bruker_2d()`:
      ! Bruker parameter file './proc2s' contains a NUL byte.

---

    Code
      read_plane()
    Condition
      Error in `measure_read_bruker_2d()`:
      ! File exceeds `max_bytes` while reading.

