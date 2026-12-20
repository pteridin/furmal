# A static, shields-style SVG badge: "furmally verified | 12/15".

#' A shields-style SVG badge
#'
#' Green when all functions are verified, red when none is, yellow otherwise.
#'
#' @param n_verified Number of verified functions.
#' @param n_total Number of functions.
#' @returns The SVG as a string, reading "furmally verified | n/m".
#' @noRd
badge_svg <- function(n_verified, n_total) {
  label <- "furmally verified"
  message <- paste0(n_verified, "/", n_total)
  colour <- if (n_total > 0 && n_verified == n_total) {
    "#4c1"
  } else if (n_verified == 0) {
    "#e05d44"
  } else {
    "#dfb317"
  }
  text_width <- \(x) round(nchar(x) * 6.5 + 10)
  lw <- text_width(label)
  mw <- text_width(message)
  w <- lw + mw
  sprintf(
    paste0(
      '<svg xmlns="http://www.w3.org/2000/svg" width="%1$d" height="20" ',
      'role="img" aria-label="%2$s: %3$s">',
      '<title>%2$s: %3$s</title>',
      '<linearGradient id="s" x2="0" y2="100%%">',
      '<stop offset="0" stop-color="#bbb" stop-opacity=".1"/>',
      '<stop offset="1" stop-opacity=".1"/></linearGradient>',
      '<clipPath id="r"><rect width="%1$d" height="20" rx="3" fill="#fff"/>',
      '</clipPath><g clip-path="url(#r)">',
      '<rect width="%4$d" height="20" fill="#555"/>',
      '<rect x="%4$d" width="%5$d" height="20" fill="%6$s"/>',
      '<rect width="%1$d" height="20" fill="url(#s)"/></g>',
      '<g fill="#fff" text-anchor="middle" ',
      'font-family="Verdana,Geneva,DejaVu Sans,sans-serif" font-size="11">',
      '<text x="%7$s" y="15" fill="#010101" fill-opacity=".3">%2$s</text>',
      '<text x="%7$s" y="14">%2$s</text>',
      '<text x="%8$s" y="15" fill="#010101" fill-opacity=".3">%3$s</text>',
      '<text x="%8$s" y="14">%3$s</text></g></svg>'
    ),
    as.integer(w),
    label,
    message,
    as.integer(lw),
    as.integer(mw),
    colour,
    format(lw / 2),
    format(lw + mw / 2)
  )
}

#' Write the badge to `.furmal/badge.svg`
#'
#' @param path Path to the project root.
#' @param n_verified,n_total See `badge_svg()`.
#' @returns The path of the badge file, invisibly.
#' @noRd
write_badge <- function(path, n_verified, n_total) {
  dir.create(furmal_dir(path), showWarnings = FALSE)
  file <- file.path(furmal_dir(path), "badge.svg")
  write_utf8(badge_svg(n_verified, n_total), file)
  invisible(file)
}
