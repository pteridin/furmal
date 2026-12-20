# furmal_approve() marks the current code verified

    Code
      n <- furmal_approve("f", path = p)
    Message
      v Approved by Tobias Heidler: `f()` (snapshot 2).

# approving already approved code writes nothing

    Code
      n <- furmal_approve("f", by = "T", path = p)
    Message
      i Already approved by T: `f()`.

# approve errors on unknown and ambiguous names

    Code
      suppressWarnings(furmal_approve("nope", by = "T", path = p))
    Condition
      Error in `furmal_approve()`:
      ! Unknown function: `nope()`.
      i Known: `f()`.

---

    Code
      suppressWarnings(furmal_approve("f", by = "T", path = p))
    Condition
      Error in `furmal_approve()`:
      ! `f()` is defined in several files: 'R/a.R' and 'R/b.R'.
      i Choose one with the `file` argument.

---

    Code
      furmal_approve(path = p)
    Condition
      Error in `furmal_approve()`:
      ! Supply function names in `fn`, a `file`, or both.

# approve warns about self-approval

    Code
      furmal_approve("f", by = "Claude", path = p)
    Condition
      Warning:
      `f()` was approved by its implementer (Claude).
      i This does not count under the four-eyes principle.
    Message
      v Approved by Claude: `f()` (snapshot 2).

# furmal_approve rejects bad fn and unknown files

    Code
      furmal_approve(1, by = "Tobias", path = p)
    Condition
      Error in `furmal_approve()`:
      ! `fn` must be a character vector of function names.

---

    Code
      furmal_approve(file = "R/zz.R", by = "Tobias", path = p)
    Condition
      Error in `furmal_approve()`:
      ! No functions found in 'R/zz.R'.

