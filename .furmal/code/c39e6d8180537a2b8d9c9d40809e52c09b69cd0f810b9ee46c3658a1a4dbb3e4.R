function(path, by) {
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
