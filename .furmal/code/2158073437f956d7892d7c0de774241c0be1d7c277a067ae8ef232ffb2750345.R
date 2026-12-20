function(
  text,
  tokens,
  targets = NULL,
  mark = NULL,
  mark_class = NULL
) {
  chars <- strsplit(text, "")[[1]]
  n <- length(chars)
  if (n == 0) {
    return("")
  }
  cls <- rep("", n)
  tgt <- rep(NA_integer_, n)
  for (k in seq_len(nrow(tokens))) {
    if (tokens$start[[k]] > n) {
      next
    }
    idx <- tokens$start[[k]]:min(tokens$end[[k]], n)
    cls[idx] <- tokens$class[[k]]
    tgt[idx] <- tokens$target[[k]]
  }
  marked <- rep(FALSE, n)
  if (!is.null(mark) && mark[[2]] >= mark[[1]]) {
    marked[mark[[1]]:min(mark[[2]], n)] <- TRUE
  }
  id <- paste(cls, tgt, marked)
  run <- cumsum(c(TRUE, id[-1] != id[-n]))
  parts <- vapply(
    split(seq_len(n), run),
    function(idx) {
      i <- idx[[1]]
      txt <- html_escape(paste(chars[idx], collapse = ""))
      linked <- !is.na(tgt[[i]])
      classes <- c(
        if (nzchar(cls[[i]])) cls[[i]],
        if (linked) {
          c("fm-call", paste0("fm-call-", targets$status[[tgt[[i]]]]))
        },
        if (marked[[i]]) mark_class
      )
      if (length(classes) == 0) {
        return(txt)
      }
      attrs <- if (linked) {
        sprintf(
          " data-key='%s' data-tip='%s'",
          html_escape(targets$key[[tgt[[i]]]]),
          html_escape(targets$tip[[tgt[[i]]]])
        )
      } else {
        ""
      }
      sprintf(
        "<span class='%s'%s>%s</span>",
        paste(classes, collapse = " "),
        attrs,
        txt
      )
    },
    character(1)
  )
  paste(parts, collapse = "")
}
