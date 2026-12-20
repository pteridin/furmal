# Review functions in a QA wizard

Opens a browser-based wizard that walks through the functions of a
project one by one. For each function it shows the current code side by
side with the last approved (or last recorded) version, highlights what
changed, and lets the reviewer

## Usage

``` r
furmal_review(
  path = here::here(),
  by = current_user(path),
  launch_browser = TRUE,
  port = NULL
)
```

## Arguments

- path:

  Path to the project root (the folder that contains `R/`).

- by:

  Name of the reviewer, recorded with each approval. Defaults to option
  `furmal.user`, then git `user.name`.

- launch_browser:

  `TRUE` to open the wizard in the system web browser, `FALSE` to only
  print its address.

- port:

  Port for the local web server, or `NULL` for a random one.

## Value

Nothing useful; called for its side effects. Returns when the wizard is
closed.

## Details

- **approve** it (same as
  [`furmal_approve()`](https://pteridin.github.io/furmal/reference/furmal_approve.md)),

- **reject** it with a note for the implementer (kept in
  `.furmal/feedback.yaml`; the function stays unverified),

- **skip** it, or

- **open** it in RStudio (or Positron) at the right line.

The list on the left shows all functions, only those still to review, or
only the verified ones, and can be searched by name. In the code, calls
to other recorded functions are coloured by their status (green
verified, orange unverified, red rejected): hover over one for its
signature and status, click it to review that function, and press `b` to
go back.

The wizard opens in the system web browser, so it can sit on one monitor
while the IDE shows the code on the other. With "Follow in IDE" switched
on, the IDE jumps to every function the wizard shows. Click a line
number of the current code to open the file at that line.

Keyboard shortcuts: `a` approve, `r` reject, `n` / right arrow next, `p`
/ left arrow previous, `b` back to the calling function, `o` open in
IDE, `u` rescan after edits, `/` search.

Set option `furmal.review_follow = FALSE` to start with "Follow in IDE"
switched off, and option `furmal.review_show` to `"todo"` or
`"verified"` to start with that list instead of all functions.

Requires the shiny package. Opening files in the IDE uses rstudioapi
when furmal runs inside RStudio or Positron; elsewhere set option
`furmal.open_file` to a `function(file, line)`.

## Examples

``` r
if (FALSE) { # \dontrun{
# Run in the RStudio console, then move the browser window to the
# second monitor.
furmal_review()
} # }
```
