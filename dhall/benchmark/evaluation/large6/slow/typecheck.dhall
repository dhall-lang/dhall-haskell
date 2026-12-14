-- Artificial type-check burden: ~0.5 seconds while type-checking this file.
-- The cost is not in parsing this small file; the `assert` forces evaluation of
-- the frozen `./eval.dhall` import once during type-checking.
-- typechecking this file evaluates long-eval once (~0.5 seconds)
let long-eval =
      ./eval.dhall
        sha256:83c1bb6f6d36f121fb13e8b48e1146105d739f79ee33784b373245e35ee92bb3

let _ = assert : long-eval 1 === 0

in  True
