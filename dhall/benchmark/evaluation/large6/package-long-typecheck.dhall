-- Single hash-protected child with typecheck-heavy burden (~0.5s to type-check `slow/typecheck.dhall`).
let slow =
      ./slow/typecheck.dhall
        sha256:797a7b7d0711361d75477c48d4442351120f1493a0844ea58180c3b41d54fbfc

in  { result = slow }
