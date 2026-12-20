# invalid bytes give a clear error naming file, line and fixes

    Code
      find_functions(p)
    Condition
      Error:
      ! 'R/a.R' is not valid UTF-8: invalid bytes on line 2.
      i furmal reads source files as UTF-8 by default.
      i If the file uses another encoding (often "windows-1252" or "latin1" on Windows), declare it in the Encoding field of 'DESCRIPTION' or as `encoding: <name>` in '.furmal/config.yaml', or re-save the file as UTF-8.

# invalid bytes for a declared encoding say where it came from

    Code
      find_functions(p)
    Condition
      Error:
      ! 'R/a.R' is not valid UTF-8: invalid bytes on line 1.
      i furmal reads source files as UTF-8, as set in the Encoding field of 'DESCRIPTION'.
      i If the file uses another encoding (often "windows-1252" or "latin1" on Windows), declare it in the Encoding field of 'DESCRIPTION' or as `encoding: <name>` in '.furmal/config.yaml', or re-save the file as UTF-8.

# an unknown encoding is reported

    Code
      source_encoding(p)
    Condition
      Error:
      ! Unknown encoding "klingon" in '.furmal/config.yaml'.
      i Use a name `iconv()` knows, such as "UTF-8" or "latin1".

