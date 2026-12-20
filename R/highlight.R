# Syntax highlighting for the review wizard. Calls to functions that furmal
# records become links ("targets"): coloured by status, with an info tooltip
# on hover, and selecting the function in the wizard on click.

token_classes <- c(
  COMMENT = "fm-t-com",
  STR_CONST = "fm-t-str",
  NUM_CONST = "fm-t-num",
  NULL_CONST = "fm-t-num",
  FUNCTION = "fm-t-kw",
  "'\\\\'" = "fm-t-kw",
  IF = "fm-t-kw",
  ELSE = "fm-t-kw",
  FOR = "fm-t-kw",
  IN = "fm-t-kw",
  WHILE = "fm-t-kw",
  REPEAT = "fm-t-kw",
  NEXT = "fm-t-kw",
  BREAK = "fm-t-kw",
  SYMBOL_FUNCTION_CALL = "fm-t-fn",
  SYMBOL_PACKAGE = "fm-t-pkg",
  SYMBOL_FORMALS = "fm-t-arg",
  SYMBOL_SUB = "fm-t-arg"
)

# Highlighted tokens of `code`, one data.frame per line of `code` with the
# columns start and end (character positions in the line), class (CSS class)
# and target (row of `targets` the token links to, or NA). Calls are linked
# when their name is in `targets$name` and they are not `pkg::` calls.
highlight_tokens <- function(code, targets = NULL) {
  lines <- split_lines(code)
  out <- rep(list(empty_tokens()), length(lines))
  pd <- terminal_tokens(code)
  if (is.null(pd)) {
    return(out)
  }
  pd$class <- unname(token_classes[pd$token])
  pd$target <- NA_integer_
  if (!is.null(targets) && nrow(targets) > 0) {
    prev <- c("", pd$token[-nrow(pd)])
    call <- pd$token == "SYMBOL_FUNCTION_CALL" &
      !prev %in% c("NS_GET", "NS_GET_INT")
    pd$target[call] <- match(pd$text[call], targets$name)
  }
  pd <- pd[!is.na(pd$class), , drop = FALSE]

  cols <- lapply(lines, char_cols)
  rows <- vector("list", length(lines))
  for (k in seq_len(nrow(pd))) {
    for (l in pd$line1[[k]]:pd$line2[[k]]) {
      if (l > length(lines)) {
        break
      }
      from <- if (l == pd$line1[[k]]) pd$col1[[k]] else 1L
      to <- if (l == pd$line2[[k]]) pd$col2[[k]] else Inf
      start <- which(cols[[l]] >= from)[1]
      end <- max(0L, which(cols[[l]] <= to))
      if (is.na(start) || end < start) {
        next
      }
      rows[[l]] <- c(
        rows[[l]],
        list(data.frame(
          start = start,
          end = end,
          class = pd$class[[k]],
          target = pd$target[[k]]
        ))
      )
    }
  }
  for (l in seq_along(lines)) {
    out[[l]] <- do.call(rbind, c(list(empty_tokens()), rows[[l]]))
  }
  out
}

empty_tokens <- function() {
  data.frame(
    start = integer(),
    end = integer(),
    class = character(),
    target = integer()
  )
}

# Terminal tokens of `code` in reading order, or NULL if it doesn't parse.
terminal_tokens <- function(code) {
  pd <- tryCatch(
    utils::getParseData(parse(text = code, keep.source = TRUE)),
    error = function(e) NULL
  )
  if (is.null(pd) || nrow(pd) == 0) {
    return(NULL)
  }
  pd <- pd[pd$terminal, , drop = FALSE]
  pd[order(pd$line1, pd$col1), , drop = FALSE]
}

# The parser's column of each character of `line` (tabs advance to the next
# multiple of 8).
char_cols <- function(line) {
  chars <- strsplit(line, "")[[1]]
  cols <- integer(length(chars))
  cur <- 1L
  for (k in seq_along(chars)) {
    cols[[k]] <- cur
    cur <- if (chars[[k]] == "\t") {
      ((cur - 1L) %/% 8L + 1L) * 8L + 1L
    } else {
      cur + 1L
    }
  }
  cols
}

# One line as HTML: `tokens` (from highlight_tokens()) become spans, linked
# tokens carry `data-key` and `data-tip` from `targets`, and characters
# `mark[1]` to `mark[2]` get `mark_class` (the changed part of a line).
highlight_line <- function(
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

# The functions calls can link to: one per name (the first definition), with
# key ("file name"), status ("ok", "todo" or "bad" when rejected) and the
# tooltip HTML.
call_targets <- function(fns, feedback) {
  fns <- fns[!duplicated(fns$name), , drop = FALSE]
  status <- ifelse(
    fns$verified,
    "ok",
    ifelse(fns$hash %in% feedback$hash, "bad", "todo")
  )
  tip <- vapply(
    seq_len(nrow(fns)),
    \(i) call_tip(fns[i, , drop = FALSE], status[[i]], feedback),
    character(1)
  )
  data.frame(
    name = fns$name,
    key = paste(fns$file, fns$name),
    status = status,
    tip = tip
  )
}

call_tip <- function(fn, status, feedback) {
  state <- switch(
    status,
    ok = sprintf(
      "&#10003; verified by %s &middot; %s",
      html_escape(fn$verified_by),
      html_escape(sub("T.*", "", fn$verified_at))
    ),
    bad = {
      notes <- feedback$note[feedback$hash == fn$hash]
      paste(
        "&#10007; not OK:",
        html_escape(truncate_text(notes[[length(notes)]]))
      )
    },
    "unverified"
  )
  implementer <- if (is.na(fn$implementer)) "unknown" else fn$implementer
  paste0(
    "<div class='fm-tip-sig'>",
    html_escape(fn_signature(fn$name, fn$code)),
    "</div><div class='fm-tip-loc'>",
    html_escape(fn$file),
    ":",
    fn$line,
    "</div><div class='fm-tip-status fm-tip-",
    status,
    "'>",
    state,
    "</div><div class='fm-tip-meta'>implemented by ",
    html_escape(implementer),
    "</div><div class='fm-tip-hint'>Click to review this function</div>"
  )
}

# `name(formals)` from the code of a function, without comments and with
# whitespace squeezed; `name(...)` when the code can't be read.
fn_signature <- function(name, code) {
  fallback <- paste0(name, "(...)")
  pd <- terminal_tokens(code)
  fun <- if (is.null(pd)) {
    NA
  } else {
    which(pd$token %in% c("FUNCTION", "'\\\\'"))[1]
  }
  if (is.na(fun)) {
    return(fallback)
  }
  depth <- 0L
  close <- NA
  for (k in seq(fun + 1L, nrow(pd))) {
    depth <- depth + (pd$token[[k]] == "'('") - (pd$token[[k]] == "')'")
    if (depth == 0L) {
      close <- k
      break
    }
  }
  if (is.na(close)) {
    return(fallback)
  }
  lines <- split_lines(code)
  keep <- lapply(lines, \(x) rep(FALSE, nchar(x)))
  for (k in seq(fun + 1L, close)) {
    if (pd$token[[k]] == "COMMENT") {
      next
    }
    for (l in pd$line1[[k]]:pd$line2[[k]]) {
      cols <- char_cols(lines[[l]])
      from <- if (l == pd$line1[[k]]) pd$col1[[k]] else 1L
      to <- if (l == pd$line2[[k]]) pd$col2[[k]] else Inf
      keep[[l]][cols >= from & cols <= to] <- TRUE
    }
  }
  # Also keep the whitespace between kept tokens, as one space.
  text <- vapply(
    seq_along(lines),
    function(l) {
      chars <- strsplit(lines[[l]], "")[[1]]
      paste(ifelse(keep[[l]], chars, " "), collapse = "")
    },
    character(1)
  )
  args <- trimws(gsub("\\s+", " ", paste(text, collapse = " ")))
  args <- gsub("\\( ", "(", gsub(" \\)", ")", gsub(" ,", ",", args)))
  truncate_text(paste0(name, args), 120)
}

truncate_text <- function(x, n = 140) {
  if (nchar(x) > n) paste0(substr(x, 1, n - 1), "\u2026") else x
}
