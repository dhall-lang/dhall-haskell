-- Single hash-protected child with eval-heavy burden (~0.5s when `offset 1` runs).
let offset =
      ./slow/eval.dhall
        sha256:d4d8b16f58a9d7d2edeb9a918281fc31ded784796e24827b2d0110c9a5b1114d

in  { result = 1 + offset 1 }
