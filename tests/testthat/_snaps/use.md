# use_furmal sets up config, build-ignore and first snapshot

    Code
      use_furmal(p, ci_level = "strict")
    Message
      v Wrote '.furmal/config.yaml'.
      v Added `^\.furmal$` to '.Rbuildignore'.
      v Added `.furmal/** text eol=lf` to '.gitattributes'.
      v Snapshot 1 written: 0/1 function verified.
      Unverified:
      * `f()` ('R/a.R')
      i Add the badge to your README:
        `[![furmal](.furmal/badge.svg)](.furmal)`

# use_furmal validates ci_level

    Code
      use_furmal(withr::local_tempdir(), ci_level = "x")
    Condition
      Error in `use_furmal()`:
      ! `ci_level` must be one of "report", "strict", or "four-eyes", not "x".

