-- Compact library whose unused field `f` has a large normal form.
-- `g` and `h` stay small, so a caller can ignore `f` after verification.
let n = 6

let hStep = λ(x : Natural) → λ(b : Bool) → if b then x else x + 1

let k =
        λ(x : Natural) →
          if    Natural/isZero x
          then  hStep x (Natural/isZero x)
          else  hStep (x + 1) (Natural/isZero x)

let f = λ(p : Natural) → Natural/fold n Natural k p

let g = λ(x : Natural) → λ(y : Natural) → x + y

let h = λ(x : Natural) → x + 1

in  { f, g, h }
