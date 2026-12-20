#' Review functions in a QA wizard
#'
#' Opens a browser-based wizard that walks through the unverified functions
#' of a project one by one. For each function it shows the current code side
#' by side with the last approved (or last recorded) version, highlights what
#' changed, and lets the reviewer
#'
#' * **approve** it (same as [furmal_approve()]),
#' * **reject** it with a note for the implementer (kept in
#'   `.furmal/feedback.yaml`; the function stays unverified),
#' * **skip** it, or
#' * **open** it in RStudio (or Positron) at the right line.
#'
#' The wizard opens in the system web browser, so it can sit on one monitor
#' while the IDE shows the code on the other. With "Follow in IDE" switched
#' on, the IDE jumps to every function the wizard shows. Click a line number
#' of the current code to open the file at that line.
#'
#' Keyboard shortcuts: `a` approve, `r` reject, `n` / right arrow next,
#' `p` / left arrow previous, `o` open in IDE, `u` rescan after edits.
#'
#' Set option `furmal.review_follow = FALSE` to start with "Follow in IDE"
#' switched off.
#'
#' Requires the shiny package. Opening files in the IDE uses rstudioapi when
#' furmal runs inside RStudio or Positron; elsewhere set option
#' `furmal.open_file` to a `function(file, line)`.
#'
#' @param path Path to the project root (the folder that contains `R/`).
#' @param by Name of the reviewer, recorded with each approval. Defaults to
#'   option `furmal.user`, then git `user.name`.
#' @param launch_browser `TRUE` to open the wizard in the system web browser,
#'   `FALSE` to only print its address.
#' @param port Port for the local web server, or `NULL` for a random one.
#' @returns Nothing useful; called for its side effects. Returns when the
#'   wizard is closed.
#' @export
#' @examples
#' \dontrun{
#' # Run in the RStudio console, then move the browser window to the
#' # second monitor.
#' furmal_review()
#' }
furmal_review <- function(
  path = here::here(),
  by = current_user(path),
  launch_browser = TRUE,
  port = NULL
) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    cli::cli_abort(c(
      "The {.pkg shiny} package is required for the review wizard.",
      "i" = "Install it with {.code install.packages(\"shiny\")}."
    ))
  }
  path <- check_project(path)
  check_string(by)
  if (!is.logical(launch_browser) || length(launch_browser) != 1) {
    cli::cli_abort("{.arg launch_browser} must be TRUE or FALSE.")
  }

  launch <- if (isTRUE(launch_browser)) {
    function(url) {
      cli::cli_inform(c("i" = "furmal review running at {.url {url}}"))
      open_external(url)
    }
  } else {
    function(url) {
      cli::cli_inform(c("i" = "furmal review running at {.url {url}}"))
    }
  }
  shiny::runApp(
    review_app(path, by),
    launch.browser = launch,
    port = port,
    quiet = TRUE
  )
  invisible()
}

# Opens a URL in the system browser (not an IDE viewer pane).
open_external <- function(url) {
  sys <- Sys.info()[["sysname"]]
  if (sys == "Darwin") {
    system2("open", shQuote(url), wait = FALSE)
  } else if (.Platform$OS.type == "windows") {
    utils::browseURL(url, browser = NULL)
  } else {
    utils::browseURL(url, browser = Sys.getenv("R_BROWSER", "xdg-open"))
  }
}

review_app <- function(path, by) {
  shiny::shinyApp(ui = review_ui(path, by), server = review_server(path, by))
}

review_ui <- function(path, by) {
  shiny::bootstrapPage(
    title = paste("furmal review:", basename(path)),
    shiny::tags$head(
      shiny::tags$style(shiny::HTML(review_css)),
      shiny::tags$script(shiny::HTML(review_js))
    ),
    shiny::div(
      class = "fm-app",
      shiny::div(
        class = "fm-top",
        shiny::div(
          class = "fm-brand",
          shiny::span(class = "fm-logo", "furmal"),
          shiny::span(class = "fm-project", basename(path))
        ),
        shiny::uiOutput("progress", class = "fm-progress"),
        shiny::div(
          class = "fm-top-right",
          shiny::checkboxInput(
            "follow",
            "Follow in IDE",
            value = getOption("furmal.review_follow", TRUE)
          ),
          shiny::checkboxInput("show_all", "Show verified", value = FALSE),
          shiny::span(class = "fm-reviewer", paste("Reviewer:", by))
        )
      ),
      shiny::div(
        class = "fm-main",
        shiny::uiOutput("queue", class = "fm-queue"),
        shiny::div(
          class = "fm-detail",
          shiny::uiOutput("detail"),
          shiny::div(
            class = "fm-actions",
            shiny::actionButton(
              "prev",
              shiny::HTML("&larr; Back <kbd>p</kbd>"),
              class = "fm-btn"
            ),
            shiny::actionButton(
              "open",
              shiny::HTML("Open in IDE <kbd>o</kbd>"),
              class = "fm-btn"
            ),
            shiny::actionButton(
              "rescan",
              shiny::HTML("Rescan <kbd>u</kbd>"),
              class = "fm-btn"
            ),
            shiny::span(class = "fm-spacer"),
            shiny::actionButton(
              "reject",
              shiny::HTML("&#10007; Not OK <kbd>r</kbd>"),
              class = "fm-btn fm-reject"
            ),
            shiny::actionButton(
              "next_fn",
              shiny::HTML("Skip <kbd>n</kbd>"),
              class = "fm-btn"
            ),
            shiny::actionButton(
              "approve",
              shiny::HTML("&#10003; Approve <kbd>a</kbd>"),
              class = "fm-btn fm-approve"
            )
          )
        )
      )
    )
  )
}

review_server <- function(path, by) {
  function(input, output, session) {
    state <- shiny::reactiveVal(build_state(path))
    history <- shiny::reactiveVal(snapshot_history(path))
    feedback <- shiny::reactiveVal(feedback_read(path))
    # The selected function is tracked by key ("file name"); `hint` is its
    # last position, used when the key leaves the queue (e.g. once approved).
    sel <- shiny::reactiveVal(NULL)
    hint <- shiny::reactiveVal(1L)

    refresh <- function() {
      state(build_state(path))
      history(snapshot_history(path))
      feedback(feedback_read(path))
    }
    queue <- shiny::reactive(review_queue(
      state(),
      all = isTRUE(input$show_all)
    ))
    keys_of <- \(q) paste(q$file, q$name)
    cur_index <- shiny::reactive({
      q <- queue()
      if (nrow(q) == 0) {
        return(0L)
      }
      i <- match(sel(), keys_of(q))
      if (length(i) == 0 || is.na(i)) max(1L, min(hint(), nrow(q))) else i
    })
    current <- shiny::reactive({
      i <- cur_index()
      if (i == 0) NULL else queue()[i, , drop = FALSE]
    })
    current_key <- shiny::reactive({
      fn <- current()
      if (is.null(fn)) NULL else keys_of(fn)
    })

    # Pin the selection to whatever is shown, so it survives queue changes.
    shiny::observe({
      key <- current_key()
      if (!is.null(key) && !identical(shiny::isolate(sel()), key)) {
        sel(key)
        hint(shiny::isolate(cur_index()))
      }
    })

    select <- function(i) {
      q <- queue()
      if (nrow(q) == 0) {
        return(invisible())
      }
      i <- max(1L, min(nrow(q), i))
      sel(keys_of(q)[[i]])
      hint(i)
    }
    step <- function(delta) select(cur_index() + delta)
    # Selects the next item once the current one is done with; if the
    # current one leaves the queue, the next one takes its position.
    advance <- function() {
      q <- queue()
      i <- cur_index()
      sel(if (i < nrow(q)) keys_of(q)[[i + 1]] else NULL)
      hint(i)
    }
    open_current <- function(line = NULL) {
      fn <- current()
      if (!is.null(fn)) {
        open_in_editor(path, fn$file, line %||% fn$line)
      }
    }

    approve <- function() {
      fn <- current()
      if (is.null(fn)) {
        return()
      }
      fresh <- build_state(path)
      row <- which(fresh$name == fn$name & fresh$file == fn$file)
      if (length(row) != 1 || fresh$hash[[row]] != fn$hash) {
        refresh()
        shiny::showNotification(
          "The code changed on disk. Please review it again.",
          type = "warning"
        )
        return()
      }
      advance()
      withCallingHandlers(
        approve_rows(path, fresh, row, by),
        warning = function(w) invokeRestart("muffleWarning"),
        message = function(m) invokeRestart("muffleMessage")
      )
      refresh()
      shiny::showNotification(
        paste0("Approved ", fn$name, "()"),
        type = "message",
        duration = 2
      )
    }

    reject <- function() {
      fn <- current()
      if (is.null(fn)) {
        return()
      }
      shiny::showModal(shiny::modalDialog(
        title = paste0("Not OK: ", fn$name, "()"),
        shiny::textAreaInput(
          "reject_note",
          "What needs to change? (saved for the implementer; Ctrl/Cmd+Enter saves)",
          width = "100%",
          rows = 5
        ),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(
            "reject_save",
            "Save and next",
            class = "fm-btn fm-reject"
          )
        ),
        easyClose = TRUE
      ))
    }

    shiny::observeEvent(input$reject_save, {
      fn <- current()
      shiny::req(fn)
      note <- trimws(input$reject_note %||% "")
      feedback_write(
        path,
        fn$name,
        fn$file,
        fn$hash,
        by,
        if (nzchar(note)) note else "(no note)"
      )
      feedback(feedback_read(path))
      shiny::removeModal()
      step(1)
    })

    shiny::observeEvent(input$approve, approve())
    shiny::observeEvent(input$reject, reject())
    shiny::observeEvent(input$next_fn, step(1))
    shiny::observeEvent(input$prev, step(-1))
    shiny::observeEvent(input$open, open_current())
    shiny::observeEvent(input$rescan, refresh())
    shiny::observeEvent(input$jump, select(as.integer(input$jump)))
    shiny::observeEvent(
      input$open_line,
      open_current(as.integer(input$open_line))
    )
    shiny::observeEvent(input$key, {
      switch(
        input$key$key,
        a = approve(),
        r = reject(),
        n = ,
        ArrowRight = step(1),
        p = ,
        ArrowLeft = step(-1),
        o = open_current(),
        u = refresh()
      )
    })
    shiny::observeEvent(current_key(), {
      if (isTRUE(input$follow)) {
        open_current()
      }
    })

    output$progress <- shiny::renderUI({
      s <- summarise_functions(state())
      pct <- if (s$functions > 0) round(100 * s$verified / s$functions) else 100
      shiny::tagList(
        shiny::div(
          class = "fm-bar",
          shiny::div(class = "fm-bar-fill", style = sprintf("width:%d%%", pct))
        ),
        shiny::span(sprintf(
          "%d / %d verified \u00b7 %d four-eyes",
          s$verified,
          s$functions,
          s$four_eyes
        ))
      )
    })

    output$queue <- shiny::renderUI({
      q <- queue()
      fb <- feedback()
      if (nrow(q) == 0) {
        return(shiny::div(class = "fm-queue-empty", "Nothing to review."))
      }
      cur <- cur_index()
      items <- lapply(seq_len(nrow(q)), function(i) {
        rejected <- q$hash[[i]] %in% fb$hash
        cls <- paste(
          "fm-item",
          if (i == cur) "fm-current",
          if (q$verified[[i]]) {
            "fm-ok"
          } else if (rejected) {
            "fm-bad"
          } else {
            "fm-todo"
          }
        )
        shiny::tags$a(
          class = cls,
          href = "#",
          onclick = sprintf(
            "Shiny.setInputValue('jump', %d, {priority: 'event'}); return false;",
            i
          ),
          shiny::span(class = "fm-dot"),
          shiny::span(class = "fm-item-name", q$name[[i]]),
          shiny::span(class = "fm-item-file", sub("^R/", "", q$file[[i]]))
        )
      })
      shiny::tagList(
        shiny::div(
          class = "fm-queue-head",
          sprintf(
            "%s (%d)",
            if (isTRUE(input$show_all)) "All functions" else "To review",
            nrow(q)
          )
        ),
        items
      )
    })

    output$detail <- shiny::renderUI({
      fn <- current()
      if (is.null(fn)) {
        s <- summarise_functions(state())
        return(shiny::div(
          class = "fm-done",
          shiny::h2("Nothing left to review"),
          shiny::p(sprintf(
            "%d of %d functions verified, %d under the four-eyes principle.",
            s$verified,
            s$functions,
            s$four_eyes
          )),
          shiny::p("Tick \u201cShow verified\u201d to browse all functions.")
        ))
      }
      prev <- previous_version(path, fn, history())
      fb <- feedback()
      fb <- fb[fb$name == fn$name | fb$hash == fn$hash, , drop = FALSE]
      review_detail(fn, prev, fb, by)
    })
  }
}

# The detail panel for one function.
review_detail <- function(fn, prev, feedback, by) {
  tags <- shiny::tags
  status <- if (fn$verified) {
    tags$span(
      class = "fm-badge fm-badge-ok",
      paste(
        "verified by",
        fn$verified_by,
        "\u00b7",
        sub("T.*", "", fn$verified_at)
      )
    )
  } else {
    tags$span(class = "fm-badge fm-badge-todo", "unverified")
  }
  own <- if (!fn$verified && identical(fn$implementer, by)) {
    tags$div(
      class = "fm-note fm-note-warn",
      "You implemented this function. Your approval does not count under the four-eyes principle."
    )
  }
  notes <- if (nrow(feedback) > 0) {
    tags$div(
      class = "fm-note fm-note-bad",
      tags$strong("Earlier feedback"),
      lapply(rev(seq_len(nrow(feedback))), function(i) {
        same <- feedback$hash[[i]] == fn$hash
        tags$div(
          class = "fm-feedback",
          tags$span(
            class = "fm-feedback-meta",
            sprintf(
              "%s \u00b7 %s%s",
              feedback$by[[i]],
              sub("T.*", "", feedback$at[[i]]),
              if (same) {
                " \u00b7 this exact code"
              } else {
                " \u00b7 an earlier version"
              }
            )
          ),
          tags$span(feedback$note[[i]])
        )
      })
    )
  }
  caption <- if (is.null(prev)) {
    "New function: no earlier version recorded."
  } else if (prev$verified) {
    sprintf(
      "Left: version approved by %s on %s (snapshot %d). Right: current code.",
      prev$verified_by,
      sub("T.*", "", prev$verified_at),
      prev$snapshot
    )
  } else {
    sprintf(
      "Left: last recorded version (snapshot %d, never approved). Right: current code.",
      prev$snapshot
    )
  }
  old_code <- if (is.null(prev)) NA_character_ else prev$code
  tags$div(
    tags$div(
      class = "fm-fn-head",
      tags$h2(class = "fm-fn-name", paste0(fn$name, "()")),
      tags$a(
        class = "fm-fn-file",
        href = "#",
        title = "Open in IDE",
        onclick = "Shiny.setInputValue('open', Date.now(), {priority: 'event'}); return false;",
        sprintf("%s:%d", fn$file, fn$line)
      ),
      status
    ),
    tags$div(
      class = "fm-meta",
      sprintf(
        "Implementer: %s \u00b7 hash %s",
        fn$implementer,
        substr(fn$hash, 1, 12)
      )
    ),
    own,
    notes,
    tags$div(class = "fm-caption", caption),
    shiny::HTML(diff_html(old_code, fn$code, first_line = fn$line))
  )
}

# Side-by-side diff as an HTML table. Line numbers of the current code are
# file line numbers (starting at `first_line`) and open the file when clicked.
diff_html <- function(old, new, first_line = 1L) {
  d <- diff_lines(old, new)
  esc <- \(x) ifelse(is.na(x), "", html_escape(x))
  new_no <- ifelse(is.na(d$new_line), NA, d$new_line + first_line - 1L)
  only_new <- all(is.na(old))
  rows <- vapply(
    seq_len(nrow(d)),
    function(i) {
      type <- d$type[[i]]
      old_text <- esc(d$old_text[[i]])
      new_text <- esc(d$new_text[[i]])
      if (type == "change") {
        parts <- inline_change(d$old_text[[i]], d$new_text[[i]])
        mark <- \(p, cls) {
          paste0(
            html_escape(p[["prefix"]]),
            "<span class='",
            cls,
            "'>",
            html_escape(p[["middle"]]),
            "</span>",
            html_escape(p[["suffix"]])
          )
        }
        old_text <- mark(parts$old, "fm-del-word")
        new_text <- mark(parts$new, "fm-add-word")
      }
      new_cell <- if (is.na(new_no[[i]])) {
        "<td class='fm-no'></td>"
      } else {
        sprintf(
          "<td class='fm-no fm-no-link' title='Open at line %1$d' onclick=\"Shiny.setInputValue('open_line', %1$d, {priority: 'event'})\">%1$d</td>",
          new_no[[i]]
        )
      }
      old_cells <- if (only_new) {
        ""
      } else {
        sprintf(
          "<td class='fm-no'>%s</td><td class='fm-code fm-old'>%s</td>",
          ifelse(is.na(d$old_line[[i]]), "", d$old_line[[i]]),
          old_text
        )
      }
      sprintf(
        "<tr class='fm-%s'>%s%s<td class='fm-code fm-new'>%s</td></tr>",
        type,
        old_cells,
        new_cell,
        new_text
      )
    },
    character(1)
  )
  paste0(
    "<div class='fm-diff-wrap'><table class='fm-diff",
    if (only_new) " fm-single",
    "'>",
    if (!only_new) {
      "<colgroup><col class='fm-col-no'><col class='fm-col-code'><col class='fm-col-no'><col class='fm-col-code'></colgroup>"
    } else {
      "<colgroup><col class='fm-col-no'><col class='fm-col-code'></colgroup>"
    },
    paste(rows, collapse = ""),
    "</table></div>"
  )
}

html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  gsub("'", "&#39;", x, fixed = TRUE)
}

review_js <- "
document.addEventListener('keydown', function(e) {
  var t = e.target;
  if (e.metaKey || e.ctrlKey || e.altKey) return;
  if (t && (t.tagName === 'TEXTAREA' || t.tagName === 'INPUT')) return;
  if (document.querySelector('.modal.in, .modal.show')) return;
  var keys = ['a', 'r', 'n', 'p', 'o', 'u', 'ArrowLeft', 'ArrowRight'];
  if (keys.indexOf(e.key) === -1) return;
  e.preventDefault();
  Shiny.setInputValue('key', {key: e.key, at: Date.now()}, {priority: 'event'});
});
$(document).on('shown.bs.modal', function() {
  var el = document.getElementById('reject_note');
  if (el) el.focus();
});
$(document).on('keydown', '#reject_note', function(e) {
  if (e.key === 'Enter' && (e.metaKey || e.ctrlKey)) {
    e.preventDefault();
    $('#reject_note').trigger('change');
    setTimeout(function() { $('#reject_save').click(); }, 50);
  }
});
$(document).on('shiny:value', function(e) {
  if (e.name === 'queue') {
    setTimeout(function() {
      var el = document.querySelector('.fm-item.fm-current');
      if (el) el.scrollIntoView({block: 'nearest'});
    }, 0);
  }
});
"

review_css <- "
:root {
  --fm-bg: #f6f7f9; --fm-panel: #ffffff; --fm-text: #1f2328;
  --fm-muted: #656d76; --fm-border: #d0d7de; --fm-accent: #3b5bdb;
  --fm-add: #e6ffec; --fm-add-word: #abf2bc; --fm-del: #ffebe9;
  --fm-del-word: #ffb3ad; --fm-ok: #1a7f37; --fm-bad: #cf222e;
  --fm-todo: #9a6700;
}
@media (prefers-color-scheme: dark) {
  :root {
    --fm-bg: #0d1117; --fm-panel: #161b22; --fm-text: #e6edf3;
    --fm-muted: #8d96a0; --fm-border: #30363d; --fm-accent: #6e8efb;
    --fm-add: #12261e; --fm-add-word: #1f6f43; --fm-del: #2d1517;
    --fm-del-word: #8e2a2f; --fm-ok: #3fb950; --fm-bad: #f85149;
    --fm-todo: #d29922;
  }
}
html, body { height: 100%; margin: 0; background: var(--fm-bg);
  color: var(--fm-text);
  font: 14px/1.45 -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif; }
.fm-app { display: flex; flex-direction: column; height: 100vh; }
.fm-top { display: flex; align-items: center; gap: 20px; padding: 8px 16px;
  background: var(--fm-panel); border-bottom: 1px solid var(--fm-border); }
.fm-logo { font-weight: 700; letter-spacing: .02em; color: var(--fm-accent);
  margin-right: 8px; }
.fm-project { color: var(--fm-muted); }
.fm-progress { flex: 1; display: flex; align-items: center; gap: 10px;
  color: var(--fm-muted); font-size: 13px; }
.fm-bar { flex: 1; max-width: 320px; height: 6px; border-radius: 3px;
  background: var(--fm-border); overflow: hidden; }
.fm-bar-fill { height: 100%; background: var(--fm-ok); }
.fm-top-right { display: flex; align-items: center; gap: 16px;
  font-size: 13px; }
.fm-top-right .form-group { margin: 0; }
.fm-top-right .checkbox { margin: 0; }
.fm-reviewer { color: var(--fm-muted); }
.fm-main { flex: 1; display: flex; min-height: 0; }
.fm-queue { width: 240px; flex: none; overflow-y: auto;
  border-right: 1px solid var(--fm-border); background: var(--fm-panel); }
.fm-queue-head { padding: 10px 12px 6px; font-size: 12px;
  text-transform: uppercase; letter-spacing: .05em; color: var(--fm-muted); }
.fm-queue-empty { padding: 12px; color: var(--fm-muted); }
.fm-item { display: flex; align-items: baseline; gap: 8px; padding: 4px 12px;
  color: var(--fm-text); text-decoration: none; border-left: 3px solid transparent; }
.fm-item:hover { background: var(--fm-bg); text-decoration: none;
  color: var(--fm-text); }
.fm-item.fm-current { background: var(--fm-bg);
  border-left-color: var(--fm-accent); font-weight: 600; }
.fm-dot { width: 8px; height: 8px; border-radius: 50%; flex: none;
  background: var(--fm-todo); }
.fm-ok .fm-dot { background: var(--fm-ok); }
.fm-bad .fm-dot { background: var(--fm-bad); }
.fm-item-name { font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
  font-size: 12.5px; overflow: hidden; text-overflow: ellipsis;
  white-space: nowrap; }
.fm-item-file { margin-left: auto; font-size: 11px; color: var(--fm-muted);
  white-space: nowrap; }
.fm-detail { flex: 1; display: flex; flex-direction: column; min-width: 0; }
.fm-detail > .shiny-html-output { flex: 1; overflow: auto; padding: 16px 20px; }
.fm-fn-head { display: flex; align-items: baseline; gap: 14px;
  flex-wrap: wrap; }
.fm-fn-name { margin: 0; font-size: 22px;
  font-family: ui-monospace, SFMono-Regular, Menlo, monospace; }
.fm-fn-file { font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
  color: var(--fm-accent); }
.fm-badge { font-size: 12px; padding: 1px 8px; border-radius: 10px;
  border: 1px solid currentColor; }
.fm-badge-ok { color: var(--fm-ok); }
.fm-badge-todo { color: var(--fm-todo); }
.fm-meta { color: var(--fm-muted); font-size: 12.5px; margin: 4px 0 10px; }
.fm-note { padding: 8px 12px; border-radius: 6px; margin: 8px 0;
  border: 1px solid var(--fm-border); font-size: 13px; }
.fm-note-warn { border-color: var(--fm-todo); }
.fm-note-bad { border-color: var(--fm-bad); }
.fm-feedback { display: flex; gap: 10px; margin-top: 4px; }
.fm-feedback-meta { color: var(--fm-muted); white-space: nowrap; }
.fm-caption { color: var(--fm-muted); font-size: 12.5px; margin: 12px 0 6px; }
.fm-diff-wrap { border: 1px solid var(--fm-border); border-radius: 6px;
  overflow: auto; background: var(--fm-panel); }
.fm-diff { border-collapse: collapse; width: 100%; table-layout: fixed;
  font: 12.5px/1.5 ui-monospace, SFMono-Regular, Menlo, monospace; }
.fm-col-no { width: 52px; }
.fm-diff td { padding: 0 8px; vertical-align: top; }
.fm-code { white-space: pre-wrap; word-break: break-word; }
.fm-old { border-right: 1px solid var(--fm-border); }
.fm-no { text-align: right; color: var(--fm-muted); user-select: none; }
.fm-no-link { cursor: pointer; }
.fm-no-link:hover { color: var(--fm-accent); text-decoration: underline; }
.fm-change .fm-old, .fm-delete .fm-old { background: var(--fm-del); }
.fm-change .fm-new, .fm-insert .fm-new { background: var(--fm-add); }
.fm-single .fm-insert .fm-new { background: transparent; }
.fm-del-word { background: var(--fm-del-word); border-radius: 2px; }
.fm-add-word { background: var(--fm-add-word); border-radius: 2px; }
.fm-actions { display: flex; align-items: center; gap: 8px;
  padding: 10px 20px; border-top: 1px solid var(--fm-border);
  background: var(--fm-panel); }
.fm-spacer { flex: 1; }
.fm-btn { border: 1px solid var(--fm-border); background: var(--fm-panel);
  color: var(--fm-text); border-radius: 6px; padding: 6px 14px;
  font-size: 13.5px; }
.fm-btn:hover { background: var(--fm-bg); color: var(--fm-text); }
.fm-btn kbd { font-size: 11px; padding: 0 4px; margin-left: 4px;
  background: transparent; color: inherit; border: 1px solid currentColor;
  box-shadow: none; opacity: .6; }
.fm-approve { background: var(--fm-ok); border-color: var(--fm-ok);
  color: #fff; font-weight: 600; }
.fm-approve:hover { filter: brightness(1.1); background: var(--fm-ok);
  color: #fff; }
.fm-reject { color: var(--fm-bad); border-color: var(--fm-bad); }
.fm-reject:hover { color: var(--fm-bad); }
.fm-done { padding: 40px; text-align: center; color: var(--fm-muted); }
.fm-done h2 { color: var(--fm-ok); }
#shiny-notification-panel { top: 44px; bottom: auto; right: 8px; }
.modal-content { background: var(--fm-panel); color: var(--fm-text); }
"
