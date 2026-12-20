# prune keeps the newest snapshots and their code

    Code
      deleted <- furmal_prune(keep = 2, path = p)
    Message
      v Deleted snapshots 1 and 2, and 2 unused code files.
    Condition
      Warning:
      Approvals recorded only in deleted snapshots are no longer restored.
      i If code is changed back to such a version, it needs a new approval.

# prune with nothing to delete says so

    Code
      deleted <- furmal_prune(keep = 2, path = p)
    Message
      i Nothing to prune: 1 snapshot.

# prune validates keep

    Code
      furmal_prune(keep = 0, path = withr::local_tempdir())
    Condition
      Error in `furmal_prune()`:
      ! `keep` must be a whole number of at least 1.

---

    Code
      furmal_prune(keep = 1.5, path = withr::local_tempdir())
    Condition
      Error in `furmal_prune()`:
      ! `keep` must be a whole number of at least 1.

