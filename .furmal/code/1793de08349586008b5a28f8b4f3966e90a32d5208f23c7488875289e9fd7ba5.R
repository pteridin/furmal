function(code, names) {
  pd <- terminal_tokens(code)
  if (is.null(pd)) {
    return(character())
  }
  prev <- c("", pd$token[-nrow(pd)])
  formals <- pd$text[pd$token == "SYMBOL_FORMALS"]
  call <- pd$token == "SYMBOL_FUNCTION_CALL" &
    !prev %in% c("NS_GET", "NS_GET_INT")
  ref <- pd$token == "SYMBOL" &
    !prev %in% c("NS_GET", "NS_GET_INT", "'$'", "'@'") &
    !pd$text %in% formals
  used <- pd$text[call | ref]
  unique(used[used %in% names])
}
