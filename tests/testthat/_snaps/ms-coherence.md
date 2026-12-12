# coherence validates panel, thresholds and output labels

    Code
      .coherence_review(anchor = "missing")
    Condition
      Error:
      ! `ion_id` must be unique and include the requested `anchor`.

---

    Code
      .coherence_review(targets = duplicate)
    Condition
      Error:
      ! `ion_id` must be unique and include the requested `anchor`.

---

    Code
      .coherence_review(targets = conflict)
    Condition
      Error:
      ! Target labels cannot replace coherence summary columns.

---

    Code
      .coherence_review(max_apex_delta = -1)
    Condition
      Error:
      ! `max_apex_delta` must be a plain finite nonnegative numeric length 1.

---

    Code
      .coherence_review(min_cosine = 2)
    Condition
      Error:
      ! `min_cosine` must be between 0 and 1.

---

    Code
      .coherence_review(min_prominence = Inf)
    Condition
      Error:
      ! `min_prominence` must be a plain finite nonnegative numeric length 1.

