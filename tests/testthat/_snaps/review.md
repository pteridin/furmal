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

# furmal_review runs the app and opens the browser

    Code
      furmal_review(p, by = "Tobias")
    Message
      i furmal review running at <http://127.0.0.1:1>

---

    Code
      furmal_review(p, by = "Tobias", launch_browser = FALSE)
    Message
      i furmal review running at <http://127.0.0.1:1>

# furmal_review needs shiny

    Code
      furmal_review(withr::local_tempdir())
    Condition
      Error in `furmal_review()`:
      ! The shiny package is required for the review wizard.
      i Install it with `install.packages("shiny")`.

