# YAML layout matches the spec

    Code
      cat(readLines(file.path(furmal_dir(p), "1.yaml")), sep = "\n")
    Output
      furmal_version: <v>
      hash_version: 1
      snapshot: 1
      created_at: '2026-12-17T21:04:00Z'
      created_by: Tobias Heidler
      summary:
        functions: 2
        verified: 1
        four_eyes: 1
      functions:
      - name: f
        file: R/a.R
        line: 1
        hash: fb80c14b2a0cb643a463d5070480ec0e8b9c6bf7e4e98bf489984c03e828c9f7
        implementer: Claude
        verified: true
        verified_by: Tobias Heidler
        verified_at: '2026-12-17T21:10:00Z'
      - name: g
        file: R/a.R
        line: 2
        hash: 08c7cd9be40268d359325ef03ac83294e4f89e5798ad1250d49cec1b6717644e
        implementer: Claude
        verified: false
        verified_by: ~
        verified_at: ~

# snapshot_read fails for a missing snapshot

    Code
      snapshot_read(p, 3)
    Condition
      Error:
      ! Snapshot '<project>/.furmal/3.yaml' does not exist.

