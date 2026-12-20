function(path, by) {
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
