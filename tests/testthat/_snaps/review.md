# furmal_review validates its arguments

    Code
      furmal_review(p, by = "")
    Condition
      Error in `furmal_review()`:
      ! `by` must be a single, non-empty string.

---

    Code
      furmal_review(p, by = "T", launch_browser = "yes")
    Condition
      Error in `furmal_review()`:
      ! `launch_browser` must be TRUE or FALSE.

