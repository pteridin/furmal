# Roxygen documentation of the recorded functions, read straight from the
# source files and shown in the review wizard.

#' Read the roxygen block above each function
#'
#' Reads each file once and takes the `#'` lines directly above each
#' definition, without the `#'` prefix (and one space after it).
#'
#' @param path Path to the project root.
#' @param fns Functions table with columns `name`, `file` and `line`.
#' @returns A named list of character vectors (empty when a function has no
#'   roxygen block), named by key `"file name"`.
#' @noRd
docs_read <- function(path, fns) {
  files <- unique(fns$file)
  sources <- lapply(
    files,
    \(f) readLines(file.path(path, f), encoding = "UTF-8", warn = FALSE)
  )
  names(sources) <- files
  docs <- lapply(seq_len(nrow(fns)), function(i) {
    roxygen_above(sources[[fns$file[[i]]]], fns$line[[i]])
  })
  names(docs) <- paste(fns$file, fns$name)
  docs
}

#' Roxygen lines directly above a line
#'
#' @param lines Lines of a source file.
#' @param line Line number of the definition.
#' @returns The `#'` lines above `line`, top to bottom, without their prefix.
#' @noRd
roxygen_above <- function(lines, line) {
  k <- line - 1L
  while (k >= 1L && grepl("^\\s*#'", lines[[k]])) {
    k <- k - 1L
  }
  if (k == line - 1L) {
    return(character())
  }
  sub("^\\s*#' ?", "", lines[(k + 1L):(line - 1L)])
}

#' Split a roxygen block into its parts
#'
#' The first paragraph is the title and the other paragraphs before the
#' first tag are the description, unless `@title` or `@description` say
#' otherwise. Continuation lines of a tag belong to that tag.
#'
#' @param lines Roxygen lines without the `#'` prefix.
#' @returns A list with `title`, `description`, `params` (a data.frame with
#'   `name` and `text`), `returns`, `examples`, `sections` (a data.frame with
#'   `heading` and `text`) and `flags` (`"export"`, `"noRd"`). Missing parts
#'   are `NULL` or empty.
#' @noRd
roxygen_parse <- function(lines) {
  starts <- grepl("^@\\w+", lines)
  chunk <- cumsum(starts)
  intro <- lines[chunk == 0]
  tags <- lapply(split(lines[chunk > 0], chunk[chunk > 0]), function(x) {
    tag <- sub("^@(\\w+).*$", "\\1", x[[1]])
    first <- trimws(sub("^@\\w+", "", x[[1]]))
    text <- paste(c(first, x[-1]), collapse = "\n")
    list(tag = tag, text = trim_blank(text))
  })
  tag_names <- vapply(tags, `[[`, character(1), "tag")
  texts <- vapply(tags, `[[`, character(1), "text")
  get <- \(tag) if (any(tag_names == tag)) texts[tag_names == tag][[1]]

  paras <- md_paragraphs(paste(intro, collapse = "\n"))
  title <- get("title") %||% if (length(paras) > 0) paras[[1]]
  description <- get("description") %||%
    if (length(paras) > 1) paste(paras[-1], collapse = "\n\n")

  is_param <- tag_names == "param"
  params <- data.frame(
    name = sub("\\s.*$", "", texts[is_param]),
    text = trim_blank(sub("^\\S+\\s*", "", texts[is_param]))
  )
  section_tags <- c(
    details = "Details",
    section = NA,
    seealso = "See also",
    note = "Note"
  )
  is_section <- tag_names %in% names(section_tags)
  headings <- section_tags[tag_names[is_section]]
  sec_texts <- texts[is_section]
  custom <- is.na(headings)
  headings[custom] <- sub(":.*$", "", sec_texts[custom])
  sec_texts[custom] <- trim_blank(sub("^[^:]*:\\s*", "", sec_texts[custom]))

  list(
    title = if (!is.null(title)) gsub("\\s*\n\\s*", " ", title),
    description = description,
    params = params,
    returns = get("returns") %||% get("return"),
    examples = get("examples"),
    sections = data.frame(heading = unname(headings), text = sec_texts),
    flags = intersect(tag_names, c("export", "noRd"))
  )
}

#' Drop leading and trailing blank lines and whitespace
#' @param x A string.
#' @returns `x`, trimmed.
#' @noRd
trim_blank <- function(x) {
  sub("\\s+$", "", sub("^\\s*\n", "", x))
}

#' Split text into paragraphs at blank lines
#' @param text A string.
#' @returns A character vector of non-empty paragraphs.
#' @noRd
md_paragraphs <- function(text) {
  paras <- trimws(strsplit(text, "\n\\s*\n")[[1]])
  paras[nzchar(paras)]
}

#' The documentation panel of the review wizard
#'
#' @param doc Roxygen lines of a function (from `docs_read()`).
#' @param targets Functions that `[fn()]` links and calls in examples link
#'   to, see `call_targets()`.
#' @returns HTML as a string.
#' @noRd
docs_html <- function(doc, targets = NULL) {
  if (length(doc) == 0) {
    return("<div class='fm-doc fm-doc-none'>No roxygen documentation.</div>")
  }
  d <- roxygen_parse(doc)
  chips <- c(
    if ("export" %in% d$flags) "<span class='fm-chip'>exported</span>",
    if ("noRd" %in% d$flags) "<span class='fm-chip'>internal</span>"
  )
  section <- function(heading, body) {
    sprintf(
      "<div class='fm-doc-sec'><div class='fm-doc-h'>%s</div>%s</div>",
      heading,
      body
    )
  }
  params <- if (nrow(d$params) > 0) {
    rows <- sprintf(
      "<tr><td class='fm-doc-arg'>%s</td><td>%s</td></tr>",
      html_escape(d$params$name),
      vapply(d$params$text, md_compact, character(1), targets = targets)
    )
    section(
      "Arguments",
      paste0(
        "<table class='fm-doc-params'>",
        paste(rows, collapse = ""),
        "</table>"
      )
    )
  }
  examples <- if (!is.null(d$examples) && nzchar(d$examples)) {
    lines <- split_lines(d$examples)
    tokens <- highlight_tokens(d$examples, targets)
    html <- vapply(
      seq_along(lines),
      \(i) highlight_line(lines[[i]], tokens[[i]], targets),
      character(1)
    )
    section(
      "Examples",
      paste0(
        "<pre class='fm-doc-ex'>",
        paste(html, collapse = "\n"),
        "</pre>"
      )
    )
  }
  sections <- vapply(
    seq_len(nrow(d$sections)),
    \(i) {
      section(
        html_escape(d$sections$heading[[i]]),
        md_block(d$sections$text[[i]], targets)
      )
    },
    character(1)
  )
  paste0(
    "<details class='fm-doc' open><summary>Documentation",
    paste(chips, collapse = ""),
    "</summary>",
    if (!is.null(d$title)) {
      sprintf("<div class='fm-doc-title'>%s</div>", md_inline(d$title, targets))
    },
    if (!is.null(d$description)) md_block(d$description, targets),
    params,
    if (!is.null(d$returns)) section("Returns", md_compact(d$returns, targets)),
    paste(sections, collapse = ""),
    examples,
    "</details>"
  )
}

#' Markdown as a block, or inline when it is a single plain paragraph
#' @param text Markdown text.
#' @param targets See `docs_html()`.
#' @returns HTML as a string.
#' @noRd
md_compact <- function(text, targets = NULL) {
  if (grepl("\n\\s*\n|(^|\n)\\s*[*-] ", text)) {
    md_block(text, targets)
  } else {
    md_inline(gsub("\\s*\n\\s*", " ", text), targets)
  }
}

#' Markdown paragraphs and bullet lists as HTML
#' @param text Markdown text.
#' @param targets See `docs_html()`.
#' @returns HTML as a string.
#' @noRd
md_block <- function(text, targets = NULL) {
  blocks <- vapply(
    md_paragraphs(text),
    function(para) {
      lines <- strsplit(para, "\n")[[1]]
      bullet <- grepl("^\\s*[*-] ", lines)
      # Text before the first bullet is a paragraph; each bullet runs on
      # until the next one.
      group <- cumsum(bullet)
      parts <- split(lines, group)
      html <- vapply(
        names(parts),
        function(g) {
          text <- paste(
            trimws(sub("^\\s*[*-] ", "", parts[[g]])),
            collapse = " "
          )
          text <- md_inline(text, targets)
          if (g == "0") {
            paste0("<p>", text, "</p>")
          } else {
            paste0("<li>", text, "</li>")
          }
        },
        character(1)
      )
      items <- names(parts) != "0"
      paste0(
        paste(html[!items], collapse = ""),
        if (any(items)) {
          paste0("<ul>", paste(html[items], collapse = ""), "</ul>")
        }
      )
    },
    character(1)
  )
  paste(blocks, collapse = "")
}

#' Inline markdown as HTML
#'
#' Handles `code`, `**bold**`, `[text](url)` and `[fn()]` / `[pkg::fn()]`
#' links; links to functions in `targets` become wizard links.
#'
#' @param text A string.
#' @param targets See `docs_html()`.
#' @returns HTML as a string.
#' @noRd
md_inline <- function(text, targets = NULL) {
  code <- gregexpr("`[^`]+`", text)
  plain <- regmatches(text, code, invert = TRUE)[[1]]
  spans <- regmatches(text, code)[[1]]
  plain <- vapply(plain, md_plain, character(1), targets = targets)
  spans <- sprintf(
    "<code>%s</code>",
    html_escape(substr(spans, 2, nchar(spans) - 1))
  )
  paste0(plain, c(spans, ""), collapse = "")
}

#' Inline markdown without code spans as HTML
#' @param text A string without code spans.
#' @param targets See `docs_html()`.
#' @returns HTML as a string.
#' @noRd
md_plain <- function(text, targets = NULL) {
  text <- html_escape(text)
  links <- gregexpr("\\[([^]]+)\\](\\(([^)]+)\\))?", text)
  regmatches(text, links) <- list(vapply(
    regmatches(text, links)[[1]],
    md_link,
    character(1),
    targets = targets
  ))
  gsub("\\*\\*([^*]+)\\*\\*", "<strong>\\1</strong>", text)
}

#' One markdown link as HTML
#' @param link `[text](url)` or `[fn()]`, already HTML-escaped.
#' @param targets See `docs_html()`.
#' @returns HTML as a string.
#' @noRd
md_link <- function(link, targets = NULL) {
  label <- sub("^\\[([^]]+)\\].*$", "\\1", link)
  url <- if (grepl("\\]\\(", link)) sub("^.*\\]\\((.*)\\)$", "\\1", link)
  if (!is.null(url)) {
    if (!grepl("^https?://", url)) {
      return(label)
    }
    return(sprintf("<a href='%s' target='_blank'>%s</a>", url, label))
  }
  if (
    !grepl("^[A-Za-z.][A-Za-z0-9._]*(::[A-Za-z.][A-Za-z0-9._]*)?\\(\\)$", label)
  ) {
    return(label)
  }
  name <- sub("\\(\\)$", "", label)
  i <- if (!is.null(targets) && !grepl("::", name)) match(name, targets$name)
  if (length(i) == 0 || is.na(i)) {
    return(paste0("<code>", label, "</code>"))
  }
  sprintf(
    "<code><span class='fm-t-fn fm-call fm-call-%s' data-key='%s' data-tip='%s'>%s</span></code>",
    targets$status[[i]],
    html_escape(targets$key[[i]]),
    html_escape(targets$tip[[i]]),
    label
  )
}
