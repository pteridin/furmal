# report_data needs a snapshot

    Code
      report_data(p)
    Condition
      Error:
      ! No snapshot found in '<project>/.furmal'.
      i Run `furmal::furmal()` first.

---

    Code
      report_data(p, snapshot = 7)
    Condition
      Error:
      ! Snapshot 7 does not exist. Available: 1.

# the full report document lists functions, code and history

    Code
      cat(qmd)
    Output
      ---
      title: "Function verification report"
      subtitle: "<project>"
      date: "<time>"
      format:
        typst:
          papersize: a4
          margin:
            x: 2cm
            y: 2cm
          fontsize: 10pt
          toc: true
          section-numbering: "1."
      ---
      
      # Summary
      
      Project **<project>**, snapshot 2, recorded <time>.
      
      **1 of 1 functions verified; 1 under the four-eyes principle.**
      
      Every function in the project's `R/` folder is identified by a hash of its code. A verification applies to exactly that code: any change other than whitespace or comments requires a new verification. Under the four-eyes principle, the verifier is not the implementer.
      
      # People
      
      ```{=typst}
      #table(
        columns: (auto, auto),
        stroke: none,
        inset: (x: 4pt, y: 3pt),
        table.hline(),
        table.header(strong("Role"), strong("Name")),
        table.hline(stroke: 0.5pt),
        "Implementer", "Claude",
        "Reviewer", "Tobias Heidler",
        table.hline(),
      )
      ```
      
      # Functions
      
      ```{=typst}
      #table(
        columns: (2fr, 1.4fr, auto, 1fr, 1fr, auto),
        stroke: none,
        inset: (x: 4pt, y: 3pt),
        table.hline(),
        table.header(strong("Function"), strong("File"), strong("Hash"), strong("Implementer"), strong("Verified by"), strong("Verified at")),
        table.hline(stroke: 0.5pt),
        text(size: 8pt, raw("f")), text(size: 8pt, raw("R/a.R")), text(size: 8pt, raw("fb80c14b")), "Claude", "Tobias Heidler", "<time>",
        table.hline(),
      )
      ```
      
      # Code and history
      
      ## f
      
      File `R/a.R`, line 1.
      
      Hash: `fb80c14b2a0cb643a463d5070480ec0e8b9c6bf7e4e98bf489984c03e828c9f7`
      
      ```r
      function() 1
      ```
      
      ```{=typst}
      #table(
        columns: (auto, auto, auto, auto, auto),
        stroke: none,
        inset: (x: 4pt, y: 3pt),
        table.hline(),
        table.header(strong("Snapshot"), strong("Hash"), strong("Status"), strong("Verified by"), strong("Verified at")),
        table.hline(stroke: 0.5pt),
        "1", text(size: 8pt, raw("fb80c14b")), "unverified", "–", "–",
        "2", text(size: 8pt, raw("fb80c14b")), "verified", "Tobias Heidler", "<time>",
        table.hline(),
      )
      ```

# furmal_report validates verbose_level

    Code
      furmal_report(p, verbose_level = "huge")
    Condition
      Error in `furmal_report()`:
      ! `verbose_level` must be one of "plain", "intermediate", or "full".

# furmal_report renders through Quarto and warns when outdated

    Code
      out <- furmal_report(p, verbose_level = "full")
    Condition
      Warning:
      The code differs from snapshot 1.
      i Run `furmal::furmal()` to record the current state.
    Message
      v Wrote '<project>/furmal-report-1-full.pdf'.

# furmal_report checks snapshot and output_file

    Code
      furmal_report(p, snapshot = "x")
    Condition
      Error in `furmal_report()`:
      ! `snapshot` must be a single snapshot number or NULL.

# check_quarto needs the quarto package and CLI

    Code
      check_quarto()
    Condition
      Error:
      ! The quarto package is required to render reports.
      i Install it with `install.packages("quarto")`.

# check_quarto needs Quarto CLI >= 1.4

    Code
      check_quarto()
    Condition
      Error:
      ! The Quarto CLI (>= 1.4) is required to render reports.
      i Install it from <https://quarto.org>.

