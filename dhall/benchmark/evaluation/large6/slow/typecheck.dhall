-- Artificial type-check burden: ~0.5 seconds while type-checking this file.
-- The cost is not in parsing this small file; the `assert` forces evaluation of
-- the frozen `./eval.dhall` import once during type-checking.
-- typechecking this file evaluates long-eval once (~0.5 seconds)
let long-eval =
      ./eval.dhall
        sha256:d4d8b16f58a9d7d2edeb9a918281fc31ded784796e24827b2d0110c9a5b1114d

let _ = assert : long-eval 1 === 0

in  True
