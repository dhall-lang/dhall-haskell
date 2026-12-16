# NFLB implementation

This note describes the machine behind [ADR 006](006-nflb.md). The
equational result is unchanged: `⇥` is still ordinary β-normalization, a
quoted NFLB is a representative of that β-class, and unfolding the `let`s
and β-reducing again yields `α(NF(e))`. What changed is how evaluation and
quoting reach that representative without allocating the expanded tree.

The production entry point is `quoteNFLB` in `Dhall.Eval`. The oracle used
by the catalog tests is `nflbOracle`, which is `NFLB.shareFactor`.

## Production quoting

```text
quoteNFLB(v) = floatClosed(pipeline(quote CompactIters v))

pipeline(t) =
    shareFactor(t)    if exprSize(t) ≤ 512
    share(t)          otherwise
```

`quote` with mode `CompactIters` walks the value. An iteration stored as
`VIter` is emitted by `quoteIter` (below). Everything else is quoted as
today's syntax.

`share` is stage 1 only: one `let` per repeated nominal subterm.
`shareFactor` is stage 1 followed by `factorTop`, the stage-2 search that
tries a uniform-iteration decomposition at every non-skeleton node.
`floatClosed` then lifts a closed `let` out to the binder that actually
captures its free variables.

Factor's search is the expensive part of quoting a record or a long
application spine. It stays on for a quoted term of at most 512 nodes so
that a hand-expanded catalog tower, which evaluation has not turned into a
`VIter`, still matches the oracle. Above that limit the search is not run.
A large iteration therefore has to already be a `VIter` before quoting.
Share still runs, and closed `let`s are still floated.

`quote` (the expanding mode, not `quoteNFLB`) is what closure
classification reads. It is not the stored normal form.

## Iterations in the value

`VIter n f s` is `f` applied `n` times to the seed `s`, with `n ≥ 1` and
`f` one `VLam`. It is not a telescope of binders. Judgmentally equal values
compare by expanding, or by peeling an application spine of the same
lambda. Forcing (`forceIter`) substitutes the frame `n` times.

Two constructors build a `VIter` instead of running the applications.

### One inert lambda applied to a neutral

`applyUserLam` classifies the closure once and caches the class on the
closure:

| Class | Meaning | Application |
| --- | --- | --- |
| `ClConst v` | The binder does not occur in the body. | Return `v`. |
| `ClId` | The body is the binder. | Return the argument. |
| `ClCtx` | One step on a variable does not fire a builtin or a β-redex, and the value is a form that may be hidden behind `VIter`. | See below. |
| `ClOther` | The step computes, returns a function, or is too large to quote while classifying. | Instantiate. |
| `ClBusy` | Classification is already in progress on this closure. | Leave a `VApp`. |

For `ClCtx`, a neutral argument becomes `VIter 1 f arg`. A `VIter` of the
same lambda (same body pointer and same environment) grows its count.
A concrete argument is instantiated, so the step runs.

"Does not fire" is `inertVar` on the quoted body together with
`suspendable` on the value. The hole may occur under `+`, `*`, `#`, text
append, `&&`/`||`/`==`/`!=` of `Bool`, `if`, `Natural/isZero`,
`Natural/even`, `Natural/odd`, field selection, projection, `Some`, a list
literal, or a record. It may not occur in a function position, and it may
not occur where substituting a variable would select a record field or
reduce a builtin. `Natural/isZero`, `even`, and `odd` are nullary builtins
applied by `App`, not constructors with a child, so the `App` case of
`inertVar` covers them.

A neutral argument is a variable, `VPrimVar`, an application, a `VIter`, or
a sum or product that has a neutral part. A list literal, a `Natural`
literal, and a record literal are not neutral.

### `Natural/fold` of an inert step

After `n` is a `Natural` literal and the other three arguments are not
variables under a binder that must stay inert, `delayedIter` may return a
`VIter` instead of the `n`-step loop:

- `n < 2`, or `n` does not fit in `Int`: run the loop.
- The step is not a `VLam` classified `ClCtx`: run the loop.
- The seed is neutral: `VIter n step seed`.
- The accumulator type is `List a` and the step is `ClCtx`: `VIter`, even
  when the seed is a concrete list. One step of an inert cons only grows a
  spine. Unrolling it while building `List/iterate` is quadratic in the
  length, and `List/length` never needs the elements.
- Otherwise, including `+ 1` on a `Natural` literal: the existing loop.
  `boundedType` still takes the shortcut that stops when a step reproduces
  its accumulator. Any other computing step uses the strict loop, which
  forces the accumulator with `forceAccWHNF` (list spines and non-list
  record fields; list-typed record fields stay thunks).

`λ(x : Natural) → x + 1` is `ClCtx`, because a variable plus one does not
become a literal. The seed of `Natural/fold n Natural (λ(x : Natural) → x + 1) 0`
is the literal `0`, and the accumulator type is `Natural`, so the loop
runs and the quoted result is the literal `n`. A Church numeral applied to
the same successor is not a `Natural/fold`. It is a chain of `vApp`s, and
each application to a `Natural` literal is banged at the call site, so it
reduces in the same tight loop.

A step that returns a function (`Natural/fold` at `Natural → Natural`, as
in composing `λ(x : Natural) → x + 1` with itself) is `ClOther` because
`returnsFunction` is true. The fold loop runs. The result is a chain of
closures, and applying that chain to `0` produces the literal.

Identity and constant steps are `ClId` and `ClConst`. They are not
suspended as a `VIter`. The fold loop, or the class itself, produces the
β-result.

`VNaturalFold` remains the value of a fold whose count is not a literal.
It is not the quoted normal form of a literal fold. Quoting it prints the
builtin application, which is the right form when the count is neutral.

### Classification must not walk the tower

Classifying instantiates the body with a fresh probe variable, then quotes
that value to see whether the probe is inert. Two cases skip the quote:

- Any captured application (`f a` where `f` is not this binder) is
  `ClOther` immediately. A fold builds a chain of such closures.
  Instantiating each one to classify it walks the chain, which is
  quadratic. Applying the closure still reduces one step.
- If the instantiated body is a `VIter` deeper than 4, a list longer than
  8, a `List/append` or `Some` of one of those, or a record with more than
  8 fields, the class is `ClOther` and the body is not quoted. Quoting
  would expand the iteration or walk the record. The head of a
  `List/iterate` spine is the seed, so the check also treats a long list
  as large even when its first element is small.

If the binder does not occur in the source body, the class is `ClConst`
and the body is evaluated once. That check is on the syntax, before the
"too large to quote" test, so a constant wide record is still computed
once and reused. Previously, refusing to quote that record also refused
the constant class, and every apply re-evaluated it.

## Quoting a `VIter`

`quoteIter` in compact mode, for `n ≥ 2` and a lambda whose binder occurs
at least once:

- Estimate the unshared ink of the tower from the hole count, the frame
  size, and `n`, capped at `compactIterThreshold` (8000).
- If that estimate, or the quoted seed, exceeds the threshold, emit
  `fastIterCompact`: one copy of the frame, shared, wrapped in a `let`,
  and a spine of `n` applications. The expanded tower is not allocated.
- Otherwise expand the `VIter` and quote the tree, so Share can still see
  identical filled frames on a small tower.

A single-hole tower that fails the ink test is built and passed to Share.
A multi-hole tower that fails the test is also built: identical filled
frames can share for less than the factored `let`, and only Share of the
expansion sees that.

### Open lets stay under the hole

`fastIter` and `fastIterCompact` share the frame with the hole's
multiplicity scaled by `n`, then peel the `let`s Share produced. A `let`
that still mentions the hole is not closed. It is wrapped back inside the
rebuilt lambda. Only the lets that do not mention the hole wrap the outer
`let f = … in f (f (… seed))`.

Scaling the multiplicity is what makes a scrutinee such as
`Natural/isZero y` worth keeping. At `n = 2` the multiplicity is often too
low and the `let` is inlined, which hides the bug. At `n = 7` Share keeps
it. If that `let` is placed outside the lambda, the hole name is captured
at the wrong scope and the normal form contains a free variable. The
partition uses `openLets` against the hole variable.

`Natural/fold 7 Natural k p` with the large2 step (`if` / `Natural/isZero`
on a free `p`) is therefore one lambda, whose body still contains the
`isZero` lets, applied seven times to `p`. The node count stays small, and
β-normalizing the stripped `let`s matches β-normalizing the source.

## List eliminators

`List/fold`, `List/length`, `List/head`, `List/last`, `List/indexed`, and
`List/reverse` match `VListLit`. A `VIter` of cons or `#` would otherwise
be quoted as a long spine, or left as an inert builtin around that spine.
Each of those builtins calls `forceIter` before the match. Expansion
builds the spine. Elements that are thunks stay thunks: `List/build`'s
`cons` is a `VHLam` and does not force its element, and a user lambda
whose binder is a list is not banged by `vApp`.

`vField` also forces a `VIter` before projecting, so a field of an
iterated record is the field of the expanded record.

`List/length` of Prelude `List/iterate` is the case this is aimed at. The
imported function is still the `List/build` encoding. Its element is
`Natural/fold index (List a) f x`. When that fold is evaluated, an inert
`f` on a list type is a `VIter` of size `index`, in time independent of
`index`. Length reads the outer spine and does not force those elements.
The lambda that returns the whole list is not quoted during
classification, because the list is longer than 8, so classification does
not expand every element either.

When a consumer does force an element (`List/head`, an `assert` that
compares the list to a literal, quoting the list), `forceIter` or
`quoteIter` produces the β-list. A small tower quotes as the concrete
list, with Share naming a repeated element. A tower past the ink threshold
quotes as the stage-2 `let` plus the spine.

## What is deliberately unchanged

- `⇥` and the standard `Natural/fold` equation. A literal count still
  unfolds in the theory. NFLB is a representative of that class, not a
  residual `Natural/fold` in the stored term.
- Ink, the keep test, and the catalog's expected terms. The oracle is
  still `shareFactor` on the β-normal form.
- Normalization-by-evaluation as the engine for β-redexes and builtins.
- The value domain does not store source `let`s. Quote introduces the
  `let`s the ink rules select.

## Tests

`Dhall.Test.NFLB` compares `normalize` to `nflbOracle` on the catalog,
checks `fastIter` against that oracle, and checks that a bounded tower
stays compact. `inertFold` adds the large2-shaped term: `λ(p : Natural) →
Natural/fold 7 Natural k p` with `k` built from `if` and `Natural/isZero`.
The normal form has a `let` and fewer than 200 nodes, and stripping the
`let`s and β-normalizing matches β-normalizing the source.

`Dhall.Test.DelayedNormalization` checks the cost model that this machine
has to keep: `List/length` of the `List/build` iterate spine and of a user
Church cons stay near-linear, Church `1000` applied to `+ 1` is the
literal `1000`, `Natural/fold` at `Natural → Natural` of `+ 1` stays
near-linear, and the identity shortcut still fires.
