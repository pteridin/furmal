#' Review functions in a QA wizard
#'
#' Opens a browser-based wizard that walks through the functions of a project
#' one by one. For each function it shows the current code side by side with
#' the last approved (or last recorded) version, highlights what changed, and
#' lets the reviewer
#'
#' * **approve** it (same as [furmal_approve()]),
#' * **reject** it with a note for the implementer (kept in
#'   `.furmal/feedback.yaml`; the function stays unverified),
#' * **skip** it, or
#' * **open** it in RStudio (or Positron) at the right line.
#'
#' The list on the left shows all functions, only those still to review, or
#' only the verified ones, and can be searched by name. In the code, calls to
#' other recorded functions are coloured by their status (green verified,
#' orange unverified, red rejected): hover over one for its signature and
#' status, click it to review that function, and press `b` to go back.
#'
#' Functions are listed upstream first: functions come before the functions
#' that call them, so the next suggestion is always one whose callees are
#' already verified. A function counts as *validated* once it and everything
#' it calls, directly or indirectly, are verified. You can still approve a
#' function before its callees; the wizard then shows what it waits on.
#'
#' The **Pipeline** view (`g`) shows the same structure as a graph, coloured
#' by status: validated (green), waiting on its callees (dashed green), ready
#' to review (orange), waiting for callees to be checked first (dashed
#' orange), rejected (red). In a [targets](https://docs.ropensci.org/targets/)
#' project (a `_targets.R` next to `R/`) the graph also shows the targets:
#' each is validated once every function it depends on is, and groups made
#' by `tarchetypes::tar_map()` are folded into one node (click to unfold).
#' Functions the pipeline uses that furmal does not record (e.g. defined in
#' `_targets.R`) are shown in grey; targets that depend on them never count
#' as validated. A dashed line links a function to one that receives its
#' result through a target; the link does not count towards the latter's
#' status. furmal only reads the pipeline's structure: it never runs
#' or changes it. Click a function to review it, a target to see what it is
#' built from; drag to pan, scroll to zoom, double-click to reset the view.
#'
#' The wizard opens in the system web browser, so it can sit on one monitor
#' while the IDE shows the code on the other. With "Follow in IDE" switched
#' on, the IDE jumps to every function the wizard shows. Click a line number
#' of the current code to open the file at that line.
#'
#' Keyboard shortcuts: `a` approve, `r` reject, `n` / right arrow next,
#' `p` / left arrow previous, `b` back to the calling function, `o` open in
#' IDE, `u` rescan after edits, `/` search, `g` list or pipeline view.
#'
#' Set option `furmal.review_follow = FALSE` to start with "Follow in IDE"
#' switched off, and option `furmal.review_show` to `"todo"` or `"verified"`
#' to start with that list instead of all functions.
#'
#' Requires the shiny package; the pipeline of a targets project also needs
#' targets and callr. Opening files in the IDE uses rstudioapi when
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
  if (!has_package("shiny")) {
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
  run_app(review_app(path, by), launch, port)
  invisible()
}

#' Run a Shiny app until it is closed
#'
#' A wrapper so tests can check `furmal_review()` without starting a server.
#'
#' @param app A Shiny app object.
#' @param launch Function called with the app's URL once it runs.
#' @param port Port, or `NULL` for a random one.
#' @returns Nothing useful.
#' @noRd
run_app <- function(app, launch, port) {
  shiny::runApp(app, launch.browser = launch, port = port, quiet = TRUE) # nocov
}

#' Open a URL in the system browser (not an IDE viewer pane)
#'
#' @param url The URL.
#' @returns Nothing useful.
#' @noRd
open_external <- function(url) {
  # nocov start: starts the system browser.
  sys <- Sys.info()[["sysname"]]
  if (sys == "Darwin") {
    system2("open", shQuote(url), wait = FALSE)
  } else if (.Platform$OS.type == "windows") {
    utils::browseURL(url, browser = NULL)
  } else {
    utils::browseURL(url, browser = Sys.getenv("R_BROWSER", "xdg-open"))
  }
  # nocov end
}

#' The review wizard as a Shiny app
#'
#' @param path Path to the project root.
#' @param by Name of the reviewer.
#' @returns A Shiny app object.
#' @noRd
review_app <- function(path, by) {
  shiny::shinyApp(ui = review_ui(path, by), server = review_server(path, by))
}

#' UI of the review wizard
#'
#' @param path Path to the project root.
#' @param by Name of the reviewer.
#' @returns A Shiny UI.
#' @noRd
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
        shiny::div(
          class = "fm-mode",
          shiny::radioButtons(
            "mode",
            NULL,
            choices = c("List" = "list", "Pipeline" = "pipeline"),
            selected = "list",
            inline = TRUE
          )
        ),
        shiny::uiOutput("progress", class = "fm-progress"),
        shiny::div(
          class = "fm-top-right",
          shiny::checkboxInput(
            "follow",
            "Follow in IDE",
            value = getOption("furmal.review_follow", TRUE)
          ),
          shiny::span(class = "fm-reviewer", paste("Reviewer:", by))
        )
      ),
      shiny::div(
        class = "fm-main",
        shiny::div(
          class = "fm-side",
          shiny::div(
            class = "fm-filter",
            shiny::textInput(
              "search",
              NULL,
              placeholder = "Search functions  /",
              width = "100%"
            ),
            shiny::radioButtons(
              "show",
              NULL,
              choices = c(
                "All" = "all",
                "To review" = "todo",
                "Verified" = "verified"
              ),
              selected = review_show_default(),
              inline = TRUE
            )
          ),
          shiny::uiOutput("queue", class = "fm-queue")
        ),
        shiny::div(
          class = "fm-graph-pane",
          shiny::uiOutput("graph", class = "fm-graph-out")
        ),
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

#' Which functions the wizard lists at the start
#'
#' @returns Option `furmal.review_show` if it is `"all"`, `"todo"` or
#'   `"verified"`, else `"all"`.
#' @noRd
review_show_default <- function() {
  show <- getOption("furmal.review_show", "all")
  if (!is.character(show) || !show[[1]] %in% c("all", "todo", "verified")) {
    show <- "all"
  }
  show[[1]]
}

#' Server of the review wizard
#'
#' @param path Path to the project root.
#' @param by Name of the reviewer.
#' @returns A Shiny server function.
#' @noRd
review_server <- function(path, by) {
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

#' The detail panel for one function
#'
#' @param fn One row of the functions table.
#' @param prev The version to compare with, from `previous_version()`.
#' @param feedback Feedback about this function.
#' @param by Name of the reviewer.
#' @param targets Functions calls link to, from `call_targets()`.
#' @param back Name of the function the reviewer came from by following a
#'   call, or `NULL`.
#' @param doc Roxygen lines of the function, from `docs_read()`.
#' @param chain Its row of `chain_status()`, or `NULL`.
#' @param received A note on the data it receives, from `data_note()`.
#' @returns A Shiny tag.
#' @noRd
review_detail <- function(
  fn,
  prev,
  feedback,
  by,
  targets = NULL,
  back = NULL,
  doc = character(),
  chain = NULL,
  received = NULL
) {
  tags <- shiny::tags
  waits <- chain_note(chain, targets)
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
  back_link <- if (!is.null(back)) {
    tags$a(
      class = "fm-back",
      href = "#",
      title = "Back to the calling function (b)",
      onclick = "Shiny.setInputValue('back', Date.now(), {priority: 'event'}); return false;",
      paste0("\u2190 Back to ", back, "()")
    )
  }
  tags$div(
    back_link,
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
    waits,
    received,
    notes,
    shiny::HTML(docs_html(doc, targets)),
    tags$div(class = "fm-caption", caption),
    shiny::HTML(diff_html(
      old_code,
      fn$code,
      first_line = fn$line,
      targets = targets
    ))
  )
}

#' The data a function receives from others through targets
#'
#' @param key Key of the function.
#' @param data Data links, from `data_edges()`.
#' @param targets Functions calls link to, from `call_targets()`, or `NULL`.
#' @returns A Shiny tag linking the functions that build its input, or `NULL`
#'   without any.
#' @noRd
data_note <- function(key, data, targets) {
  data <- data[data$to == paste0("fn:", key), , drop = FALSE]
  if (nrow(data) == 0) {
    return(NULL)
  }
  items <- vapply(
    seq_len(nrow(data)),
    function(i) {
      from <- sub("^fn:", "", data$from[[i]])
      j <- match(from, targets$key)
      sprintf(
        "<span class='fm-call fm-call-%s' data-key='%s'%s>%s()</span> (via <code>%s</code>)",
        if (length(j) == 0 || is.na(j)) "todo" else targets$status[[j]],
        html_escape(from),
        if (length(j) == 0 || is.na(j)) {
          ""
        } else {
          sprintf(" data-tip='%s'", html_escape(targets$tip[[j]]))
        },
        html_escape(sub(".* ", "", from)),
        html_escape(data$via[[i]])
      )
    },
    character(1)
  )
  shiny::tags$div(
    class = "fm-note fm-data-note",
    shiny::HTML(sprintf(
      "Receives data from %s.",
      paste(items, collapse = ", ")
    ))
  )
}

#' What a function waits on before it counts as validated
#'
#' @param chain Its row of `chain_status()`, or `NULL`.
#' @param targets Functions calls link to, from `call_targets()`.
#' @returns A Shiny tag naming (up to three of) the functions it calls that
#'   are not validated, as links, or `NULL` when it waits on nothing.
#' @noRd
chain_note <- function(chain, targets) {
  if (
    is.null(chain) ||
      nrow(chain) != 1 ||
      !chain$chain %in% c("blocked", "waiting") ||
      length(chain$waits_on[[1]]) == 0
  ) {
    return(NULL)
  }
  keys <- chain$waits_on[[1]]
  more <- length(keys) - 3
  keys <- utils::head(keys, 3)
  links <- vapply(
    keys,
    function(key) {
      i <- match(key, targets$key)
      status <- if (is.na(i)) "todo" else targets$status[[i]]
      sprintf(
        "<span class='fm-call fm-call-%s' data-key='%s'%s>%s()</span>",
        status,
        html_escape(key),
        if (is.na(i)) {
          ""
        } else {
          sprintf(" data-tip='%s'", html_escape(targets$tip[[i]]))
        },
        html_escape(sub(".* ", "", key))
      )
    },
    character(1)
  )
  shiny::tags$div(
    class = "fm-note fm-chain-note",
    shiny::HTML(sprintf(
      "Calls %s%s, which %s not validated yet; this counts as validated only once %s.",
      paste(links, collapse = ", "),
      if (more > 0) sprintf(" +%d more", more) else "",
      if (length(keys) == 1 && more <= 0) "is" else "are",
      if (length(keys) == 1 && more <= 0) "it is" else "they are"
    ))
  )
}

#' What the chain markers in the list mean
#' @noRd
chain_titles <- c(
  validated = "Validated: it and everything it calls are verified",
  waiting = "Verified, but calls functions that are not validated yet",
  ready = "Ready: everything it calls is validated",
  blocked = "Calls functions that are not validated yet: check those first",
  rejected = "Rejected"
)

#' Side-by-side diff as an HTML table
#'
#' Syntax highlighted, with calls to `targets` linked.
#'
#' @param old,new Code as a string (`NA` for a new function).
#' @param first_line File line number of the first line of `new`; line numbers
#'   of the current code open the file when clicked.
#' @param targets Functions calls link to, from `call_targets()`.
#' @returns HTML as a string.
#' @noRd
diff_html <- function(old, new, first_line = 1L, targets = NULL) {
  d <- diff_lines(old, new)
  new_no <- ifelse(is.na(d$new_line), NA, d$new_line + first_line - 1L)
  only_new <- all(is.na(old))
  old_tokens <- if (only_new) list() else highlight_tokens(old, targets)
  new_tokens <- highlight_tokens(new, targets)
  side <- function(text, line, tokens, mark = NULL, mark_class = NULL) {
    if (is.na(line)) {
      return("")
    }
    highlight_line(text, tokens[[line]], targets, mark, mark_class)
  }
  # Character range of the middle part from inline_change().
  middle <- \(p) nchar(p[["prefix"]]) + c(1L, nchar(p[["middle"]]))
  rows <- vapply(
    seq_len(nrow(d)),
    function(i) {
      type <- d$type[[i]]
      old_mark <- new_mark <- NULL
      if (type == "change") {
        parts <- inline_change(d$old_text[[i]], d$new_text[[i]])
        old_mark <- middle(parts$old)
        new_mark <- middle(parts$new)
      }
      old_text <- side(
        d$old_text[[i]],
        d$old_line[[i]],
        old_tokens,
        old_mark,
        "fm-del-word"
      )
      new_text <- side(
        d$new_text[[i]],
        d$new_line[[i]],
        new_tokens,
        new_mark,
        "fm-add-word"
      )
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

#' Escape text for HTML
#'
#' @param x A character vector.
#' @returns `x` with `& < > " '` escaped.
#' @noRd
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
  if (t && t.id === 'search' && e.key === 'Escape') {
    $(t).val('').trigger('change').blur();
    return;
  }
  var typing = t && (t.tagName === 'TEXTAREA' ||
    (t.tagName === 'INPUT' && t.type !== 'radio' && t.type !== 'checkbox'));
  if (typing) return;
  if (document.querySelector('.modal.in, .modal.show')) return;
  if (e.key === '/') {
    e.preventDefault();
    document.getElementById('search').focus();
    return;
  }
  if (e.key === 'g') {
    e.preventDefault();
    var other = document.querySelector('input[name=mode]:not(:checked)');
    if (other) $(other).prop('checked', true).trigger('change');
    return;
  }
  var keys = ['a', 'r', 'n', 'p', 'b', 'o', 'u', 'ArrowLeft', 'ArrowRight'];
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
var fmTip = null;
function fmHideTip() { if (fmTip) fmTip.style.display = 'none'; }
$(document).on('mouseenter', '.fm-call, .fm-node[data-tip]', function() {
  if (!fmTip) {
    fmTip = document.createElement('div');
    fmTip.className = 'fm-tip';
    document.body.appendChild(fmTip);
  }
  fmTip.innerHTML = this.getAttribute('data-tip');
  fmTip.style.display = 'block';
  var r = this.getBoundingClientRect();
  var left = Math.min(r.left, window.innerWidth - fmTip.offsetWidth - 8);
  var top = r.bottom + 6;
  if (top + fmTip.offsetHeight > window.innerHeight - 8) {
    top = r.top - fmTip.offsetHeight - 6;
  }
  fmTip.style.left = Math.max(8, left) + 'px';
  fmTip.style.top = top + 'px';
});
$(document).on('mouseleave', '.fm-call, .fm-node', fmHideTip);
$(document).on('click', '.fm-call', function(e) {
  e.preventDefault();
  fmHideTip();
  Shiny.setInputValue('goto', this.getAttribute('data-key'),
    {priority: 'event'});
});
function fmSetMode() {
  var el = document.querySelector('input[name=mode]:checked');
  var app = document.querySelector('.fm-app');
  if (el && app) app.setAttribute('data-mode', el.value);
}
$(document).on('change', 'input[name=mode]', fmSetMode);
$(fmSetMode);
// Pan (drag) and zoom (wheel) of the pipeline graph; kept across re-renders.
var fmView = {x: 0, y: 0, k: 1}, fmDrag = null, fmMoved = false;
var fmFitted = false;
// The first time the graph is shown, zoom out (to at most 50 %) to fit it.
function fmFit() {
  var pane = document.querySelector('.fm-graph-scroll');
  var svg = pane && pane.querySelector('svg');
  if (fmFitted || !svg || pane.clientWidth === 0) return;
  fmFitted = true;
  var w = svg.width.baseVal.value, h = svg.height.baseVal.value;
  var k = Math.min(1, pane.clientWidth / w, pane.clientHeight / h);
  fmView = {x: 0, y: 0, k: Math.max(0.5, k)};
}
function fmApplyView() {
  fmFit();
  var vp = document.querySelector('.fm-graph .fm-viewport');
  if (vp) vp.setAttribute('transform',
    'translate(' + fmView.x + ' ' + fmView.y + ') scale(' + fmView.k + ')');
}
$(document).on('wheel', '.fm-graph-scroll', function(e) {
  var ev = e.originalEvent, svg = this.querySelector('svg');
  if (!svg) return;
  e.preventDefault();
  var r = svg.getBoundingClientRect();
  var px = ev.clientX - r.left, py = ev.clientY - r.top;
  var k = Math.min(3, Math.max(0.2, fmView.k * Math.exp(-ev.deltaY / 400)));
  fmView.x = px - (px - fmView.x) * k / fmView.k;
  fmView.y = py - (py - fmView.y) * k / fmView.k;
  fmView.k = k;
  fmApplyView();
});
$(document).on('mousedown', '.fm-graph-scroll', function(e) {
  fmDrag = {x: e.clientX - fmView.x, y: e.clientY - fmView.y,
    sx: e.clientX, sy: e.clientY};
  fmMoved = false;
});
$(document).on('mousemove', function(e) {
  if (!fmDrag) return;
  if (Math.abs(e.clientX - fmDrag.sx) + Math.abs(e.clientY - fmDrag.sy) > 3) {
    fmMoved = true;
    fmHideTip();
  }
  fmView.x = e.clientX - fmDrag.x;
  fmView.y = e.clientY - fmDrag.y;
  fmApplyView();
});
$(document).on('mouseup', function() { fmDrag = null; });
$(document).on('dblclick', '.fm-graph-scroll', function() {
  fmView = {x: 0, y: 0, k: 1};
  fmApplyView();
});
$(document).on('click', '.fm-node', function(e) {
  e.preventDefault();
  if (fmMoved) return;
  fmHideTip();
  var id = this.getAttribute('data-id');
  if (id.indexOf('fn:') === 0) {
    Shiny.setInputValue('goto', this.getAttribute('data-key'),
      {priority: 'event'});
  } else if (id.indexOf('grp:') === 0) {
    Shiny.setInputValue('fold', id, {priority: 'event'});
  } else if (id.indexOf('tar:') === 0) {
    Shiny.setInputValue('target', id, {priority: 'event'});
  }
});
$(document).on('shiny:value', function(e) {
  if (e.name === 'graph') { fmHideTip(); setTimeout(fmApplyView, 0); }
  if (e.name === 'detail') fmHideTip();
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
  --fm-todo: #9a6700; --fm-orange: #bc4c00;
  --fm-t-kw: #8250df; --fm-t-str: #0a3069; --fm-t-num: #0550ae;
  --fm-t-com: #6e7781; --fm-t-fn: #24292f; --fm-t-arg: #953800;
}
@media (prefers-color-scheme: dark) {
  :root {
    --fm-bg: #0d1117; --fm-panel: #161b22; --fm-text: #e6edf3;
    --fm-muted: #8d96a0; --fm-border: #30363d; --fm-accent: #6e8efb;
    --fm-add: #12261e; --fm-add-word: #1f6f43; --fm-del: #2d1517;
    --fm-del-word: #8e2a2f; --fm-ok: #3fb950; --fm-bad: #f85149;
    --fm-todo: #d29922; --fm-orange: #f0883e;
    --fm-t-kw: #d2a8ff; --fm-t-str: #a5d6ff; --fm-t-num: #79c0ff;
    --fm-t-com: #8b949e; --fm-t-fn: #e6edf3; --fm-t-arg: #ffa657;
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
.fm-side { width: 260px; flex: none; display: flex; flex-direction: column;
  border-right: 1px solid var(--fm-border); background: var(--fm-panel); }
.fm-filter { padding: 10px 12px 4px; border-bottom: 1px solid var(--fm-border); }
.fm-filter .form-group { margin: 0 0 6px; }
.fm-filter input[type=text] { width: 100%; padding: 4px 8px; font-size: 13px;
  border: 1px solid var(--fm-border); border-radius: 6px;
  background: var(--fm-bg); color: var(--fm-text); }
.fm-filter input[type=text]:focus { outline: none;
  border-color: var(--fm-accent); }
.fm-filter .shiny-options-group { display: flex; }
.fm-filter .radio-inline { flex: 1; margin: 0; padding: 0; font-size: 12px; }
.fm-filter .radio-inline input { position: absolute; opacity: 0; }
.fm-filter .radio-inline span { display: block; text-align: center;
  padding: 3px 0; border: 1px solid var(--fm-border); margin-left: -1px;
  color: var(--fm-muted); cursor: pointer; }
.fm-filter .radio-inline:first-child span { border-radius: 6px 0 0 6px;
  margin-left: 0; }
.fm-filter .radio-inline:last-child span { border-radius: 0 6px 6px 0; }
.fm-filter .radio-inline input:checked + span { background: var(--fm-accent);
  border-color: var(--fm-accent); color: #fff; }
.fm-filter .radio-inline input:focus-visible + span {
  outline: 2px solid var(--fm-accent); outline-offset: 1px; }
.fm-queue { flex: 1; overflow-y: auto; }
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
  background: var(--fm-orange); }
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
.fm-done h2.fm-none { color: var(--fm-muted); }
.fm-doc { margin: 10px 0 4px; padding: 8px 12px; border-radius: 6px;
  border: 1px solid var(--fm-border); background: var(--fm-panel);
  font-size: 13px; }
.fm-doc > summary { cursor: pointer; color: var(--fm-muted); font-size: 11.5px;
  text-transform: uppercase; letter-spacing: .05em; }
.fm-doc[open] > summary { margin-bottom: 6px; }
.fm-doc-none { color: var(--fm-muted); font-style: italic; }
.fm-chip { margin-left: 8px; padding: 0 6px; border-radius: 8px;
  border: 1px solid var(--fm-border); text-transform: none; letter-spacing: 0; }
.fm-doc-title { font-weight: 600; font-size: 14px; margin-bottom: 4px; }
.fm-doc p { margin: 0 0 6px; }
.fm-doc ul { margin: 0 0 6px; padding-left: 20px; }
.fm-doc code { font-size: 12px; padding: 0 3px; border-radius: 3px;
  background: var(--fm-bg); color: inherit; }
.fm-doc-sec { margin-top: 6px; }
.fm-doc-h { font-size: 11.5px; color: var(--fm-muted); text-transform: uppercase;
  letter-spacing: .05em; margin-bottom: 2px; }
.fm-doc-params { border-collapse: collapse; }
.fm-doc-params td { padding: 1px 12px 1px 0; vertical-align: top; }
.fm-doc-arg { font: 600 12px ui-monospace, SFMono-Regular, Menlo, monospace;
  white-space: nowrap; }
.fm-doc-ex { margin: 0; padding: 6px 8px; background: var(--fm-bg);
  border: none; border-radius: 4px; color: var(--fm-text);
  font: 12px/1.5 ui-monospace, SFMono-Regular, Menlo, monospace; }
.fm-tip-title { margin: 2px 0; }
.fm-back { display: inline-block; margin-bottom: 6px; font-size: 12.5px;
  color: var(--fm-accent); }
.fm-t-kw { color: var(--fm-t-kw); }
.fm-t-str { color: var(--fm-t-str); }
.fm-t-num { color: var(--fm-t-num); }
.fm-t-com { color: var(--fm-t-com); font-style: italic; }
.fm-t-fn { color: var(--fm-t-fn); }
.fm-t-pkg { color: var(--fm-muted); }
.fm-t-arg { color: var(--fm-t-arg); }
.fm-call { cursor: pointer; font-weight: 600; border-radius: 2px;
  text-decoration: underline dotted; text-underline-offset: 3px; }
.fm-call:hover { text-decoration-style: solid; }
.fm-call-ok { color: var(--fm-ok); }
.fm-call-todo { color: var(--fm-orange); }
.fm-call-bad { color: var(--fm-bad); }
.fm-call-ok:hover { background: color-mix(in srgb, var(--fm-ok) 15%, transparent); }
.fm-call-todo:hover {
  background: color-mix(in srgb, var(--fm-orange) 15%, transparent); }
.fm-call-bad:hover {
  background: color-mix(in srgb, var(--fm-bad) 15%, transparent); }
.fm-tip { position: fixed; z-index: 2000; display: none; max-width: 460px;
  padding: 8px 10px; border-radius: 6px; font-size: 12.5px;
  background: var(--fm-panel); color: var(--fm-text);
  border: 1px solid var(--fm-border); box-shadow: 0 4px 14px rgba(0,0,0,.18);
  pointer-events: none; }
.fm-tip-sig { font: 600 12.5px ui-monospace, SFMono-Regular, Menlo, monospace;
  word-break: break-word; }
.fm-tip-loc { font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
  color: var(--fm-muted); font-size: 11.5px; margin-bottom: 4px; }
.fm-tip-ok { color: var(--fm-ok); }
.fm-tip-todo { color: var(--fm-orange); }
.fm-tip-bad { color: var(--fm-bad); }
.fm-tip-meta { color: var(--fm-muted); }
.fm-tip-hint { color: var(--fm-muted); font-size: 11px; margin-top: 4px;
  font-style: italic; }
#shiny-notification-panel { top: 44px; bottom: auto; right: 8px; }
.modal-content { background: var(--fm-panel); color: var(--fm-text); }
.fm-mode .form-group { margin: 0; }
.fm-mode .shiny-options-group { display: flex; }
.fm-mode .radio-inline { margin: 0; padding: 0; font-size: 12.5px; }
.fm-mode .radio-inline input { position: absolute; opacity: 0; }
.fm-mode .radio-inline span { display: block; padding: 2px 12px;
  border: 1px solid var(--fm-border); margin-left: -1px;
  color: var(--fm-muted); cursor: pointer; }
.fm-mode .radio-inline:first-child span { border-radius: 6px 0 0 6px;
  margin-left: 0; }
.fm-mode .radio-inline:last-child span { border-radius: 0 6px 6px 0; }
.fm-mode .radio-inline input:checked + span { background: var(--fm-accent);
  border-color: var(--fm-accent); color: #fff; }
.fm-mode .radio-inline input:focus-visible + span {
  outline: 2px solid var(--fm-accent); outline-offset: 1px; }
.fm-graph-pane { display: none; }
.fm-app[data-mode=pipeline] .fm-side { display: none; }
.fm-app[data-mode=pipeline] .fm-graph-pane { display: flex;
  flex: 1 1 55%; min-width: 0; border-right: 1px solid var(--fm-border);
  background: var(--fm-panel); }
.fm-app[data-mode=pipeline] .fm-detail { flex: 1 1 45%; }
.fm-graph-out { flex: 1; display: flex; flex-direction: column; min-width: 0; }
.fm-legend { padding: 8px 14px; font-size: 12.5px; color: var(--fm-muted);
  border-bottom: 1px solid var(--fm-border); }
.fm-lg i { display: inline-block; width: 8px; height: 8px; border-radius: 50%;
  margin-right: 5px; background: var(--fm-muted); }
.fm-lg.fm-st-validated i { background: var(--fm-ok); }
.fm-lg.fm-st-waiting i { background: transparent;
  box-shadow: inset 0 0 0 2px var(--fm-ok); }
.fm-lg.fm-st-ready i { background: var(--fm-orange); }
.fm-lg.fm-st-blocked i { background: transparent;
  box-shadow: inset 0 0 0 2px var(--fm-orange); }
.fm-lg.fm-st-rejected i { background: var(--fm-bad); }
.fm-notice { margin: 8px 14px 0; padding: 6px 10px; border-radius: 6px;
  border: 1px solid var(--fm-todo); font-size: 12.5px; }
.fm-graph-scroll { flex: 1; overflow: hidden; cursor: grab;
  min-height: 0; }
.fm-graph-scroll:active { cursor: grabbing; }
.fm-graph { display: block; user-select: none; }
.fm-edge { fill: none; stroke: var(--fm-border); stroke-width: 1.6; }
.fm-edge-todo { stroke: var(--fm-orange); stroke-opacity: .55; }
.fm-edge-data { stroke-dasharray: 5 4; }
.fm-node { cursor: pointer; }
.fm-node-box, .fm-node-stack { fill: var(--fm-panel); stroke: var(--fm-border);
  stroke-width: 1.5; }
.fm-kind-target .fm-node-box, .fm-kind-group .fm-node-box,
.fm-kind-group .fm-node-stack { rx: 16px; }
.fm-node-dot { fill: var(--fm-muted); }
.fm-node-label { font: 12.5px ui-monospace, SFMono-Regular, Menlo, monospace;
  fill: var(--fm-text); }
.fm-node-fn { fill: var(--fm-muted); font-style: italic; }
.fm-node:hover .fm-node-box { stroke-width: 2.5; }
.fm-st-validated .fm-node-box { stroke: var(--fm-ok);
  fill: color-mix(in srgb, var(--fm-ok) 10%, var(--fm-panel)); }
.fm-st-validated .fm-node-dot { fill: var(--fm-ok); }
.fm-st-waiting .fm-node-box { stroke: var(--fm-ok); stroke-dasharray: 5 3; }
.fm-st-waiting .fm-node-dot { fill: var(--fm-panel); stroke: var(--fm-ok);
  stroke-width: 2; }
.fm-st-ready .fm-node-box, .fm-st-pending .fm-node-box {
  stroke: var(--fm-orange); stroke-width: 2.2; }
.fm-st-ready .fm-node-box {
  filter: drop-shadow(0 0 4px color-mix(in srgb, var(--fm-orange) 55%, transparent)); }
.fm-st-ready .fm-node-dot, .fm-st-pending .fm-node-dot { fill: var(--fm-orange); }
.fm-st-blocked .fm-node-box { stroke: var(--fm-orange); stroke-opacity: .5;
  stroke-dasharray: 5 3; }
.fm-st-blocked .fm-node-dot { fill: var(--fm-panel); stroke: var(--fm-orange);
  stroke-width: 2; }
.fm-st-blocked .fm-node-label { fill: var(--fm-muted); }
.fm-st-rejected .fm-node-box { stroke: var(--fm-bad);
  fill: color-mix(in srgb, var(--fm-bad) 10%, var(--fm-panel)); }
.fm-st-rejected .fm-node-dot { fill: var(--fm-bad); }
.fm-st-unrecorded .fm-node-box, .fm-st-none .fm-node-box {
  stroke-dasharray: 3 3; }
.fm-sel .fm-node-box { stroke: var(--fm-accent); stroke-width: 3;
  stroke-dasharray: none; }
.fm-dim { opacity: .38; }
.fm-chain { margin-left: 2px; font-size: 10px; line-height: 1;
  white-space: nowrap; }
.fm-chain-ready::after { content: 'ready'; color: var(--fm-orange);
  border: 1px solid currentColor; border-radius: 6px; padding: 0 4px; }
.fm-chain-blocked::after { content: 'waits'; color: var(--fm-muted); }
.fm-chain-waiting::after { content: 'waits'; color: var(--fm-ok); }
.fm-chain-note { border-color: var(--fm-orange); }
.fm-target h2 { margin: 0 0 6px; font-size: 20px; }
.fm-target h3 { font-size: 12px; text-transform: uppercase; letter-spacing: .05em;
  color: var(--fm-muted); margin: 16px 0 6px; }
.fm-target ul { padding-left: 18px; margin: 0; }
.fm-target-kind { font-size: 12px; color: var(--fm-muted); font-weight: 400; }
.fm-target-cmd { border: 1px solid var(--fm-border); border-radius: 6px;
  padding: 8px 10px; background: var(--fm-panel);
  font: 12.5px/1.5 ui-monospace, SFMono-Regular, Menlo, monospace; }
.fm-pill { font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
  padding: 2px 12px; border-radius: 14px; border: 2px solid var(--fm-border); }
.fm-pill i { display: inline-block; width: 9px; height: 9px; border-radius: 50%;
  margin-right: 8px; background: var(--fm-muted); }
.fm-pill.fm-st-validated { border-color: var(--fm-ok); }
.fm-pill.fm-st-validated i { background: var(--fm-ok); }
.fm-pill.fm-st-pending { border-color: var(--fm-orange); }
.fm-pill.fm-st-pending i { background: var(--fm-orange); }
.fm-pill.fm-st-rejected { border-color: var(--fm-bad); }
.fm-pill.fm-st-rejected i { background: var(--fm-bad); }
.fm-pill.fm-st-unrecorded, .fm-pill.fm-st-none { border-style: dashed; }
.fm-unrec { font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
  color: var(--fm-muted); }
.fm-muted { color: var(--fm-muted); }
"
