function(x) {
  ticks <- strrep("`", max_backtick_run(x) + 1)
  pad <- if (grepl("`", x, fixed = TRUE)) " " else ""
  paste0(ticks, pad, x, pad, ticks)
}
