# check_project needs an existing folder

    Code
      check_project(file.path(tempdir(), "no-such-folder"))
    Condition
      Error:
      ! `path` must be an existing folder.

