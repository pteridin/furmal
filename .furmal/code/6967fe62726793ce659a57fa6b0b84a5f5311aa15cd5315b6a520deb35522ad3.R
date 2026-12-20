function(link, targets = NULL) {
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
