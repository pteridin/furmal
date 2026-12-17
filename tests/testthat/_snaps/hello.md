# hello() validates its input

    Code
      hello(1)
    Condition
      Error:
      ! `name` must be a single, non-missing string.

---

    Code
      hello(c("a", "b"))
    Condition
      Error:
      ! `name` must be a single, non-missing string.

