-- Single hash-protected import-free child with a large AST (~0.5s per
-- structural traverse/denote). Probes the second Source walk after Code load.
let slow =
      ./slow/walk.dhall
        sha256:8b4e16e4ce7eabf37cf827cf0896728a472498489f6520911739ec1c5e88ea13

in  { result = slow }
