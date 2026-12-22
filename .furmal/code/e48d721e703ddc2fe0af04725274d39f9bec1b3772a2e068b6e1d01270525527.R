function(path, by) {
  function(input, output, session) {
    state <- shiny::reactiveVal(build_state(path))
    history <- shiny::reactiveVal(snapshot_history(path))
    feedback <- shiny::reactiveVal(feedback_read(path))
    # The selected function is tracked by key ("file name"); `hint` is its
    # last position, used when the key leaves the queue (e.g. once approved).
    sel <- shiny::reactiveVal(NULL)
    hint <- shiny::reactiveVal(1L)
    # Filters live here, not only in the inputs, so a jump can reset them
    # and select its target in one go.
    show <- shiny::reactiveVal(review_show_default())
    search <- shiny::reactiveVal("")
    # Keys of the functions a call was followed from, for `b`.
    trail <- shiny::reactiveVal(character())
    # The pipeline is read (in a separate R process) the first time the
    # pipeline view is opened, and again on rescan.
    reader <- getOption("furmal.pipeline_reader", pipeline_read)
    pipeline <- shiny::reactiveVal(NULL)
    pipeline_loaded <- FALSE
    read_pipeline <- function() {
      pipeline(reader(path))
      pipeline_loaded <<- TRUE
    }
    unfolded <- shiny::reactiveVal(character())
    # Id of the target shown instead of a function, or NULL.
    sel_target <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$mode, {
      if (identical(input$mode, "pipeline") && !pipeline_loaded) {
        read_pipeline()
      }
    })
    shiny::observeEvent(input$show, show(input$show))
    shiny::observeEvent(input$search, search(input$search))

    refresh <- function() {
      state(build_state(path))
      history(snapshot_history(path))
      feedback(feedback_read(path))
    }
    rescan <- function() {
      refresh()
      if (pipeline_loaded) {
        read_pipeline()
      }
    }
    edges <- shiny::reactive(call_edges(state()))
    chain <- shiny::reactive(chain_status(state(), edges(), feedback()))
    queue <- shiny::reactive(
      review_queue(state(), show(), search(), review_order(state(), edges()))
    )
    docs <- shiny::reactive(docs_read(path, state()))
    targets <- shiny::reactive(call_targets(state(), feedback(), docs()))
    graph <- shiny::reactive({
      pipe <- pipeline()
      folded <- setdiff(unique(pipe$groups$group), unfolded())
      graph_layout(furmal_graph(state(), feedback(), pipe, folded))
    })
    inputs <- shiny::reactive(data_edges(state(), pipeline()))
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
    # Selects the next function that is ready for review (everything it
    # calls validated) once the current one is done with, else the next
    # unverified one, else the next one. With `approved`, the current one
    # counts as verified already. If the current one leaves the queue, the
    # next one takes its position.
    advance <- function(approved = FALSE) {
      q <- queue()
      i <- cur_index()
      fns <- state()
      if (approved) {
        fns$verified[keys_of(fns) == keys_of(q)[[i]]] <- TRUE
      }
      ch <- chain_status(fns, edges(), feedback())
      todo <- !fns$verified[match(keys_of(q), keys_of(fns))]
      ready <- ch$chain[match(keys_of(q), ch$key)] == "ready"
      after <- seq_len(nrow(q)) > i
      later <- c(which(todo & ready & after), which(todo & after))
      nxt <- if (length(later) > 0) later[[1]] else i + 1
      sel(if (nxt <= nrow(q)) keys_of(q)[[nxt]] else NULL)
      hint(i)
    }
    # Selects the function with `key`, clearing the filters if they hide it.
    show_key <- function(key) {
      if (!key %in% keys_of(state())) {
        return(FALSE)
      }
      if (!key %in% keys_of(queue())) {
        show("all")
        search("")
        shiny::updateRadioButtons(session, "show", selected = "all")
        shiny::updateTextInput(session, "search", value = "")
      }
      sel(key)
      TRUE
    }
    goto <- function(key) {
      from <- current_key()
      if (!identical(key, from) && show_key(key) && !is.null(from)) {
        trail(c(trail(), from))
      }
    }
    go_back <- function() {
      t <- trail()
      if (length(t) > 0) {
        trail(t[-length(t)])
        show_key(t[[length(t)]])
      }
    }
    open_current <- function(line = NULL) {
      fn <- current()
      if (!is.null(fn)) {
        open_in_editor(path, fn$file, line %||% fn$line)
      }
    }

    approve <- function() {
      fn <- current()
      if (is.null(fn) || !is.null(sel_target())) {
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
      advance(approved = TRUE)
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
      if (is.null(fn) || !is.null(sel_target())) {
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
      advance()
    })

    shiny::observeEvent(input$approve, approve())
    shiny::observeEvent(input$reject, reject())
    shiny::observeEvent(input$next_fn, {
      sel_target(NULL)
      step(1)
    })
    shiny::observeEvent(input$prev, {
      sel_target(NULL)
      step(-1)
    })
    shiny::observeEvent(input$open, open_current())
    shiny::observeEvent(input$rescan, rescan())
    shiny::observeEvent(input$jump, {
      sel_target(NULL)
      select(as.integer(input$jump))
    })
    shiny::observeEvent(input$goto, {
      sel_target(NULL)
      goto(as.character(input$goto))
    })
    shiny::observeEvent(input$back, {
      sel_target(NULL)
      go_back()
    })
    shiny::observeEvent(input$target, {
      id <- as.character(input$target)
      if (id %in% graph()$nodes$id) {
        sel_target(id)
      }
    })
    shiny::observeEvent(input$fold, {
      name <- sub("^grp:", "", as.character(input$fold))
      u <- unfolded()
      unfolded(if (name %in% u) setdiff(u, name) else c(u, name))
      t <- sel_target()
      if (!is.null(t) && !t %in% graph()$nodes$id) {
        sel_target(NULL)
      }
    })
    shiny::observeEvent(
      input$open_line,
      open_current(as.integer(input$open_line))
    )
    shiny::observeEvent(input$key, {
      if (input$key$key %in% c("n", "p", "b", "ArrowLeft", "ArrowRight")) {
        sel_target(NULL)
      }
      switch(
        input$key$key,
        a = approve(),
        r = reject(),
        n = ,
        ArrowRight = step(1),
        p = ,
        ArrowLeft = step(-1),
        b = go_back(),
        o = open_current(),
        u = rescan()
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
        msg <- if (nzchar(trimws(search()))) {
          "No matches."
        } else if (show() == "verified") {
          "Nothing verified yet."
        } else {
          "Nothing to review."
        }
        return(shiny::div(class = "fm-queue-empty", msg))
      }
      cur <- cur_index()
      ch <- chain()
      q_chain <- ch$chain[match(keys_of(q), ch$key)]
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
          shiny::span(
            class = paste0("fm-chain fm-chain-", q_chain[[i]]),
            title = chain_titles[[q_chain[[i]]]]
          ),
          shiny::span(class = "fm-item-file", sub("^R/", "", q$file[[i]]))
        )
      })
      shiny::tagList(
        shiny::div(
          class = "fm-queue-head",
          sprintf(
            "%s (%d)",
            switch(
              show(),
              all = "All functions",
              todo = "To review",
              verified = "Verified"
            ),
            nrow(q)
          )
        ),
        items
      )
    })

    output$graph <- shiny::renderUI({
      if (!identical(input$mode, "pipeline")) {
        return(NULL)
      }
      g <- graph()
      selected <- sel_target() %||%
        (if (!is.null(current_key())) paste0("fn:", current_key()))
      shiny::HTML(paste0(
        graph_legend(g),
        "<div class='fm-graph-scroll'>",
        graph_svg(g, selected, graph_tips(g, targets())),
        "</div>"
      ))
    })

    output$detail <- shiny::renderUI({
      t <- sel_target()
      if (!is.null(t)) {
        g <- graph()
        html <- target_panel_html(g, t, pipeline(), targets())
        grp <- g$nodes$group[g$nodes$id == t]
        fold <- if (length(grp) == 1 && !is.na(grp)) {
          sprintf(
            "<a class='fm-back' href='#' onclick=\"Shiny.setInputValue('fold', '%s', {priority: 'event'}); return false;\">Fold %s</a>",
            html_escape(grp),
            html_escape(sub("^grp:", "", grp))
          )
        } else {
          ""
        }
        return(shiny::HTML(paste0(fold, html)))
      }
      fn <- current()
      if (is.null(fn) && (nzchar(trimws(search())) || show() != "todo")) {
        return(shiny::div(
          class = "fm-done",
          shiny::h2(class = "fm-none", "No function matches"),
          shiny::p("Change the search or pick \u201cAll\u201d on the left.")
        ))
      }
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
          shiny::p("Pick \u201cAll\u201d on the left to browse all functions.")
        ))
      }
      prev <- previous_version(path, fn, history())
      fb <- feedback()
      fb <- fb[fb$name == fn$name | fb$hash == fn$hash, , drop = FALSE]
      t <- trail()
      back <- if (length(t) > 0) sub(".* ", "", t[[length(t)]])
      doc <- docs()[[keys_of(fn)]]
      ch <- chain()
      review_detail(
        fn,
        prev,
        fb,
        by,
        targets(),
        back,
        doc,
        ch[ch$key == keys_of(fn), , drop = FALSE],
        data_note(keys_of(fn), inputs(), targets())
      )
    })
  }
}
