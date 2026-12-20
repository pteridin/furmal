# unparseable files and a missing R/ folder are errors

    Code
      find_functions(p)
    Condition
      Error:
      ! Can't parse 'R/bad.R'.
      x R/bad.R:1:16: unexpected '{'

---

    Code
      find_functions(q)
    Condition
      Error in `find_functions()`:
      ! No 'R/' folder found in '<project>'.

# duplicate names are kept and warned about

    Code
      fns <- find_functions(p)
    Condition
      Warning:
      Function defined more than once: `f()`.
      i Each definition is recorded separately.

