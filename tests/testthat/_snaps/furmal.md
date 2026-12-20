# furmal() writes 1.yaml, archive and badge; rerun writes nothing

    Code
      furmal(p, implementer = "Claude")
    Message
      v Snapshot 1 written: 0/1 function verified.
      Unverified:
      * `f()` ('R/a.R')

---

    Code
      furmal(p)
    Message
      i No changes since snapshot 1: 0/1 function verified.
      Unverified:
      * `f()` ('R/a.R')

# furmal() validates its arguments

    Code
      furmal(path = 1)
    Condition
      Error in `furmal()`:
      ! `path` must be a single, non-empty string.

---

    Code
      furmal(withr::local_tempdir(), implementer = 2)
    Condition
      Error in `furmal()`:
      ! `implementer` must be a single, non-empty string or NULL.

