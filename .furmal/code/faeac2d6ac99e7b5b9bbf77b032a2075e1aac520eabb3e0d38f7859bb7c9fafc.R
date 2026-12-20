function(lines) {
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
