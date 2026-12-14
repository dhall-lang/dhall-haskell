-- Single hash-protected child with eval-heavy burden (~0.5s when `offset 1` runs).
let offset =
      ./slow/eval.dhall
        sha256:83c1bb6f6d36f121fb13e8b48e1146105d739f79ee33784b373245e35ee92bb3

in  { result = 1 + offset 1 }
