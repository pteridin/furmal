# furmal: Track Human Verification of R Functions by Code Hash

Keeps a formal record that every function in an R package or project has
been checked by a human, preferably by someone other than its author
(four-eyes principle). Each top-level function in 'R/' is identified by
a hash of its code that ignores whitespace and comments; approvals
belong to that hash and are stored in plain YAML snapshots next to the
code. Includes a side-by-side review wizard, a configurable check for
continuous integration, a badge and a client report rendered with
'Quarto'.

## See also

Useful links:

- <https://github.com/pteridin/furmal>

- <https://pteridin.github.io/furmal/>

- Report bugs at <https://github.com/pteridin/furmal/issues>

## Author

**Maintainer**: Tobias Heidler <git.tobias@heidler.ovh>

Authors:

- Tobias Heidler <git.tobias@heidler.ovh>
