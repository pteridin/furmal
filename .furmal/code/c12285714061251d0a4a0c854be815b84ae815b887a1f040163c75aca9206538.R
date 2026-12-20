function(fns) {
  verified <- fns$verified %in% TRUE
  four_eyes <- verified &
    !is.na(fns$verified_by) &
    fns$verified_by != fns$implementer
  list(
    functions = nrow(fns),
    verified = sum(verified),
    four_eyes = sum(four_eyes)
  )
}
