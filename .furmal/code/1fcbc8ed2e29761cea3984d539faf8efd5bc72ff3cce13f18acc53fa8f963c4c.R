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
