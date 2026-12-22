function(ids, edges) {
  n <- length(ids)
  from <- match(edges$from, ids)
  to <- match(edges$to, ids)
  ok <- !is.na(from) & !is.na(to)
  succ <- split(to[ok], factor(from[ok], levels = seq_len(n)))
  index <- rep(NA_integer_, n)
  low <- integer(n)
  on_stack <- logical(n)
  stack <- integer()
  comp <- rep(NA_integer_, n)
  counter <- 0L
  ncomp <- 0L

  visit <- function(v) {
    counter <<- counter + 1L
    index[[v]] <<- counter
    low[[v]] <<- counter
    stack <<- c(stack, v)
    on_stack[[v]] <<- TRUE
    for (w in succ[[v]]) {
      if (is.na(index[[w]])) {
        visit(w)
        low[[v]] <<- min(low[[v]], low[[w]])
      } else if (on_stack[[w]]) {
        low[[v]] <<- min(low[[v]], index[[w]])
      }
    }
    if (low[[v]] == index[[v]]) {
      ncomp <<- ncomp + 1L
      repeat {
        w <- stack[[length(stack)]]
        stack <<- stack[-length(stack)]
        on_stack[[w]] <<- FALSE
        comp[[w]] <<- ncomp
        if (w == v) break
      }
    }
  }
  for (v in seq_len(n)) {
    if (is.na(index[[v]])) visit(v)
  }
  comp
}
