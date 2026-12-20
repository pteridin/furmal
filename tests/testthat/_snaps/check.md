# report level summarises and never fails

    Code
      furmal_check(p, level = "report")
    Message
      i furmal (report): 0/1 function verified, 0 under the four-eyes principle.

# strict fails on unverified functions

    Code
      furmal_check(p, level = "strict")
    Message
      i furmal (strict): 0/1 function verified, 0 under the four-eyes principle.
    Condition
      Error in `furmal_check()`:
      ! furmal check failed at level "strict".
      x Unverified: `f()`.

# four-eyes fails on self-approval, strict passes

    Code
      furmal_check(p, level = "four-eyes")
    Message
      i furmal (four-eyes): 1/1 function verified, 0 under the four-eyes principle.
    Condition
      Error in `furmal_check()`:
      ! furmal check failed at level "four-eyes".
      x Verified only by their implementer: `f()`.

# four-eyes passes when someone else approved

    Code
      furmal_check(p, level = "four-eyes")
    Message
      i furmal (four-eyes): 1/1 function verified, 1 under the four-eyes principle.
      v furmal check passed at level "four-eyes".

# level defaults to config.yaml and is validated

    Code
      furmal_check(p)
    Message
      i furmal (strict): 0/1 function verified, 0 under the four-eyes principle.
    Condition
      Error in `furmal_check()`:
      ! furmal check failed at level "strict".
      x Unverified: `f()`.

---

    Code
      furmal_check(p, level = "lenient")
    Condition
      Error in `furmal_check()`:
      ! `level` must be one of "report", "strict", or "four-eyes", not "lenient".

