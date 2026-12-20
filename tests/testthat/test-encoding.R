# Fixtures are written byte for byte, so they are the same on every platform.
code_utf8 <- "f <- function() \"Gr\u00fc\u00dfe\" # \u00e4"

local_bytes_project <- function(bytes, files = list(), env = parent.frame()) {
  p <- local_project(files, env = env)
  writeBin(bytes, file.path(p, "R", "a.R"))
  p
}
utf8_bytes <- function(x) charToRaw(enc2utf8(x))
latin1_bytes <- function(x) charToRaw(iconv(x, "UTF-8", "latin1"))
lf <- as.raw(10)
crlf <- as.raw(c(13, 10))
bom <- as.raw(c(0xef, 0xbb, 0xbf))

expected_hash <- function() {
  find_functions(local_bytes_project(c(utf8_bytes(code_utf8), lf)))$hash
}

test_that("BOM, CRLF and CR line endings don't change code or hash", {
  for (bytes in list(
    c(bom, utf8_bytes(code_utf8), lf),
    c(utf8_bytes(code_utf8), crlf, utf8_bytes("g <- 1"), crlf),
    c(utf8_bytes(code_utf8), as.raw(13), utf8_bytes("g <- 1"))
  )) {
    fns <- find_functions(local_bytes_project(bytes))
    expect_equal(fns$hash, expected_hash())
    expect_equal(fns$code, "function() \"Gr\u00fc\u00dfe\"")
  }
})

test_that("DESCRIPTION's Encoding is used and the hash matches UTF-8", {
  p <- local_bytes_project(
    c(latin1_bytes(code_utf8), lf),
    list(DESCRIPTION = c("Package: x", "Encoding: latin1"))
  )
  fns <- find_functions(p)
  expect_equal(fns$hash, expected_hash())
  expect_equal(fns$code, "function() \"Gr\u00fc\u00dfe\"")
  expect_equal(Encoding(fns$code), "UTF-8")
})

test_that("encoding in .furmal/config.yaml overrides DESCRIPTION", {
  p <- local_bytes_project(
    c(latin1_bytes(code_utf8), lf),
    list(
      DESCRIPTION = c("Package: x", "Encoding: UTF-8"),
      ".furmal/config.yaml" = "encoding: latin1"
    )
  )
  expect_equal(source_encoding(p), structure("latin1", from = "config"))
  expect_equal(find_functions(p)$hash, expected_hash())
})

test_that("source_encoding defaults to UTF-8", {
  p <- local_project()
  expect_equal(source_encoding(p), structure("UTF-8", from = "default"))
})

test_that("invalid bytes give a clear error naming file, line and fixes", {
  p <- local_bytes_project(c(
    utf8_bytes("g <- 1"),
    lf,
    latin1_bytes(code_utf8),
    lf
  ))
  expect_snapshot(find_functions(p), error = TRUE)
})

test_that("invalid bytes for a declared encoding say where it came from", {
  p <- local_bytes_project(
    c(latin1_bytes(code_utf8), lf),
    list(DESCRIPTION = c("Package: x", "Encoding: UTF-8"))
  )
  expect_snapshot(find_functions(p), error = TRUE)
})

test_that("an unknown encoding is reported", {
  p <- local_project(list(".furmal/config.yaml" = "encoding: klingon"))
  expect_snapshot(source_encoding(p), error = TRUE)
})

test_that("docs_read uses the source encoding", {
  p <- local_bytes_project(
    c(latin1_bytes("#' Gr\u00fc\u00dfe"), lf, latin1_bytes(code_utf8), lf),
    list(DESCRIPTION = c("Package: x", "Encoding: latin1"))
  )
  expect_equal(docs_read(p, find_functions(p))[[1]], "Gr\u00fc\u00dfe")
})

test_that("write_utf8 writes UTF-8 with LF line endings", {
  file <- withr::local_tempfile()
  write_utf8(c("a\u00fc", "b\r\nc"), file)
  expect_identical(
    readBin(file, "raw", 100),
    c(utf8_bytes("a\u00fc"), lf, utf8_bytes("b"), lf, utf8_bytes("c"), lf)
  )
})

test_that(".furmal files are UTF-8 with LF, whatever the sources use", {
  p <- local_bytes_project(
    c(latin1_bytes(code_utf8), crlf),
    list(DESCRIPTION = c("Package: x", "Encoding: latin1"))
  )
  suppressMessages(furmal(p, implementer = "J\u00fcrgen"))
  feedback_write(p, "f", "R/a.R", "h", "Tobias", "Sch\u00f6n")
  files <- list.files(furmal_dir(p), recursive = TRUE, full.names = TRUE)
  expect_length(files, 4)
  for (file in files) {
    bytes <- readBin(file, "raw", file.size(file))
    expect_equal(sum(bytes == as.raw(13)), 0, label = basename(file))
    expect_identical(validUTF8(rawToChar(bytes)), TRUE, label = basename(file))
  }
  expect_equal(snapshot_latest(p)$functions$implementer, "J\u00fcrgen")
  expect_match(archive_read(p, snapshot_latest(p)$functions$hash), "\u00fc")
})

test_that("an empty file has no lines", {
  p <- local_bytes_project(raw())
  expect_equal(read_source(p, "R/a.R"), character())
  expect_equal(nrow(find_functions(p)), 0)
})

test_that("read_source splits non-UTF-8 files into lines", {
  p <- local_bytes_project(
    c(latin1_bytes("a\u00fc"), crlf, latin1_bytes("b"), as.raw(13), lf, lf),
    list(DESCRIPTION = c("Package: x", "Encoding: latin1"))
  )
  expect_equal(read_source(p, "R/a.R"), c("a\u00fc", "b", ""))
})
