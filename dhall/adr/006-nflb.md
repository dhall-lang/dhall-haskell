# ADR 006: Normal form with let-bindings (NFLB)

Status: accepted. The stored normal form is NFLB followed by
α-normalization. The semantic hash, the semantic cache, and every output
that prints a normal form use `⇝`. `Dhall.Core.CSE` remains an optional
printer pass (`--cse`) and is not the hash.

## Context

Dhall's normal form is the strong β-normal form. Every `let` is
substituted, including under lambdas, and every β-redex is fired, including
under lambdas. The equational theory is simple and the normal form is
unique, but the term that comes out can be exponentially larger than the
source. The usual cause is duplication: a binding or a function argument
is copied once per use, and those uses sit under lambdas, so the copies
appear in the value that is stored, printed, and hashed.

NFLB is a representative of that same β-class. It is a property of the
class: a compact tower, an application that β-reduces to that tower, and
the hand-expanded tower have one result. Reduction under lambdas still
happens. A `let` in the result is one the ink rules below select for a
repeated nominal subterm or a uniform iteration. An unrelated redex left
under a lambda is not part of this normal form, and neither is a binding
kept only because of the order in which subterms were visited.

The existing `Dhall.Core.CSE` pass already prints some sharing as `let`s.
It is a presentation of an expression that has already been fully
normalized. It decides by pretty-printed character count, extracts
candidates greedily, and is specified not to be used for `normalize` or
for the semantic hash. NFLB is that idea turned into the normal form
itself, with a fixed ink measure, a fixed order, and one extra case the
character-count pass does not cover: a tower of applications of one large
function to a neutral argument.

## Decision

NFLB is a function of today's α-normal form. For a well-typed expression
`e`,

```text
NFLB(e) = α(Factor(Share(α(NF(e)))))
```

The same function is the judgment `t₀ ⇝ t₁` in
[Judgment form](#judgment-form). That judgment is written in the notation of
the Dhall standard. It does not replace the β-rules for `⇥`.

The equation names the term. [How NFLB is computed](#how-nflb-is-computed)
names the allocations. The production normalizer reaches this term without
allocating `NF(e)`.

`NF` is today's β-normal form, the `t₁` of `⇥` inside the equation. `α` is
today's α-normalization, every binder spelled `_`. `Share` and `Factor` are
the two stages below. A source `let` is not itself the normal form. The
result depends only on the β-class, so the compact source, an application
that β-reduces to the same tower, and the hand-expanded tower have one
NFLB. The machine still keeps a large source binding stored once when
`Share` or `Factor` would reintroduce a `let` for that value.

Unfolding an NFLB and normalizing again returns `α(NF(e))`:

- A stage-1 let unfolds by substitution alone.
- A stage-2 let unfolds by substitution and then by the β-steps that
  define the iteration. Those steps produce the subterm `Factor` replaced.

Therefore `e` and `e'` are judgmentally equal in today's theory exactly
when their NFLBs are α-equal. NFLB does not change the equational theory.
It changes the representative of each equivalence class.

### Ink

Ink is a structural size, not a pretty-printed width. Name length and
layout must not decide whether two expressions have the same normal form.

- A variable costs 1.
- A `Bool` literal costs 2. A `Natural` or `Integer` literal whose payload
  is `v` costs `1 + max(1, ⌈log₂(1 + |v|)⌉)`.
- A `Double` literal costs 4. That cost is a constant, not the length of
  `show`. Two copies are kept. One copy is not.
- A `Date`, `Time`, or `TimeZone` literal costs 1, the same as any other
  childless constructor.
- A chunk-free `Text` literal costs 1 plus its character length. A `Text`
  literal with interpolations costs 1, plus the character length of every
  literal chunk, plus the ink of each interpolated expression. There is
  no extra node per chunk. A `Bytes` literal costs 1 plus its byte length.
- Any other constructor costs 1 plus the ink of its rendered children.
- `let x = u in b` costs `1 + ‖u‖ + ‖b‖`.
- `λ(y : A) → b` costs `1 + ‖A‖ + ‖b‖`.

Rendered children are defined in stage 1: a child that stage 1 keeps
contributes a variable, cost 1, and an inlined child contributes its own
rendered ink. The character length of a `Text` and the byte length of a
`Bytes` value are part of the leaf, so a large text or byte string is
eligible to be shared.

### Stage 1: share repeated nominal subterms

Assign every binder in `α(NF(e))` a distinct identity, in left-to-right
preorder of the α-normal tree. Record fields stay in the order today's
normal form already canonicalizes.

A **nominal subterm** is a subtree in which each variable points at one of
those binder identities. Two occurrences are the same node when their
nominal subterms are equal. The same de Bruijn pattern under two different
lambdas is two nodes. `λ_. 0 + 0` inside one function and `λ_. 0 + 0`
inside another do not share one `let`, because the two `0`s are different
bindings. The whole closed function still can.

This is the same distinction `Dhall.Core.CSE` draws with a capture
environment. A `NodeId` in `CoreGraph` is not enough on its own:
interning merges de Bruijn-equal open terms, including terms whose free
indices resolve to different binders.

The minimal nominal DAG is unique for `α(NF(e))`. The **tree
multiplicity** `m(n)` of a node is the number of times it occurs in the
tree. On the DAG it is the usual path count: the root has multiplicity 1,
and each incoming edge adds the multiplicity of its parent. A saturated
counter is enough for the test below, because once `m` is past a small
bound determined by the node's ink the comparison no longer changes.

The **rendered ink** `c(n)` is computed bottom-up, children before
parents:

- if a child is kept as a let, it contributes 1;
- if a child is written out, it contributes `c(child)`.

**Keep a stage-1 let for `n` exactly when**

```text
(m(n) - 1) · c(n) > m(n) + 1
```

Every other node is written out at each use. The inequality is the ink of
`m` copies against the ink of one right-hand side, one `let` node, and a
variable at each use. It has a fixed threshold:

| rendered ink `c` | copies required before a let is kept |
|---|---|
| 1 | never |
| 2 | 4 or more |
| 3 | 3 or more |
| 4 or more | 2 or more |

Consequences that the table is there to make obvious:

- A variable, a constructor of a builtin type, or any other one-node term
  is never bound.
- `λ(z : Natural) → z` has rendered ink 3 (lambda, domain, variable), not 2.
  Two copies stay written out (`3 > 3` is false). Three copies are kept
  (`6 > 4`).
- Two copies of any subterm of rendered ink 4 or more become one let.
- A subterm that occurs once is written out, however large it is. A `let`
  around a single use adds a node and saves nothing.
- The root has multiplicity 1, so the whole term is not wrapped in an
  extra let merely for being the root.

A kept node is placed at one scope:

- No free binder: the let is at the root. The right-hand side is closed,
  apart from references to lets bound outside it.
- Otherwise: the let is at the start of the body of the innermost free
  binder of the node. Every occurrence of a nominal node lies under all of
  its free binders, and those binders are nested, so the innermost one is
  unique and covers every occurrence.

Stage-1 lets carry no type annotation. The right-hand side contains no
`let` of its own except where a nested scope (a lambda or Π inside the
right-hand side) has its own block. Sibling bindings at one scope form a
single block, ordered in § Ordering.

A node that fails the inequality has `c ≤ 3` and `m ≤ 3`, so writing it
out duplicates it at most three times. The ink of the stage-1 term is
therefore linear in the number of nominal DAG nodes, not in the number of
tree occurrences. A normal form whose only blow-up is repeated copies of
one subterm, including copies under lambdas, shrinks to a constant number
of copies of that subterm plus the unshared skeleton.

### Stage 2: name a uniform iteration

Stage 1 does not see a chain of distinct frames. After full substitution
of

```dhall
let many_f = λ(f : Natural → Natural) → λ(x : Natural) → f (f (f (… x)))
let f = λ(y : Natural) → big y
in  many_f f
```

the ordinary normal form is `big` wrapped around `big` wrapped around `x`,
`n` times. Each frame is a different nominal subterm, because each one
contains the remainder of the tower as a proper subterm. Stage 1 shares
whatever closed pieces `big` has, and it copies, once per application, the
part of `big` that mentions `y`. If that part is most of the body, the
normal form is still `Θ(n · |big|)`.

That substitution does not enable any further builtin redex when the
argument is neutral: it is headed by the free `x`, or by an application
that is itself stuck. The copies are real, and they are also redundant.
The term is exactly `Cⁿ[x]` for the context `C` given by the body of `f`.
Stage 2 writes that context down once.

A **uniform context** is an ordinary normal-form term `B` together with a
variable `y` that occurs free in `B` at least once. All free occurrences
of `y` are holes, and every hole is filled with the same term:

```text
C⁰[s]     = s
Cᵏ⁺¹[s]   = B with every free y replaced by Cᵏ[s]
```

Replacement is capture-avoiding. A triple `(C, s, n)` **decomposes** a
term `t` when `n ≥ 2` and `Cⁿ[s] = t`. The context is **primitive** when
there is no context `D` and integer `k ≥ 2` such that `C[z] = Dᵏ[z]` for a
fresh `z`. The decomposition is **maximal** when `s` is not itself
`C[s']`. For a primitive context, maximality determines `n` and `s`.

`Factor` walks the stage-1 term top-down. At a subterm `t`:

1. Collect every maximal primitive decomposition of `t`. Stage-1 variables
   count as ordinary variables, so a closed piece that stage 1 already
   named is part of the context skeleton rather than part of the hole.
2. If several decompositions remain, keep the one with the greatest `n`.
   If several still remain, keep the one with the fewest holes. If several
   still remain, keep the one whose hole positions are lexicographically
   smallest in preorder of `α(NF(e))`.
3. Let `A` be the type of `s` in `α(NF(e))`. That type equals the type of
   `t`, because every iterate has the same type. Build

   ```dhall
   let f = λ(y : A) → B' in f (f (… s' …))
   ```

   with `n` applications, right-nested, `B' = Factor(Share(B))`, and
   `s' = Factor(s)`. The `let` carries no annotation. The lambda does,
   because Dhall requires a type on a function.
4. Commit this replacement only when its ink is strictly smaller than the
   stage-1 ink of `t`. Otherwise leave `t` and recurse into its children.
5. When the replacement is committed, do not also factor an inner iterate
   of the same context. The inner structure is the body `B`, written once.
   The seed `s` is still factored on its own, so an iteration that sits
   inside the seed is eligible.

The new binding is placed by the stage-1 scope rule, applied to
`λ(y : A) → B`. If `B` mentions only `y`, the function is closed and the
`let` floats to the root, which is the shape of the `many_f` example. If
`B` mentions an outer binder, the `let` sits at the start of that binder's
body.

Top-down matters. A tower `C⁴[x]` is one primitive decomposition of depth
4. Factoring an inner `C²[x]` first would hide the outer period and could
emit two lets where one is the canonical choice. The greatest-`n`
tie-break picks the primitive one-step context over a context that is
itself an iteration, which is what "primitive" already excludes; the
tie-break is there for decompositions that are primitive and still
incomparable.

### The `many_f` case

Start from

```dhall
let many_f = λ(f : Natural → Natural) → λ(x : Natural) → f (f (f x))
let f = λ(y : Natural) → big y
in  many_f f
```

with three applications for the illustration. Today's normalizer
substitutes both lets and fires every β-redex under the resulting lambda.

**`big` does not mention `y`.** Each application returns the same closed
term and ignores its argument. The ordinary normal form is

```dhall
λ(x : Natural) → big
```

one copy of `big`. There is no iteration left, stage 2 does not fire, and
the compact let-tower would be a larger representative of the same value.
NFLB keeps the collapsed form.

**`big` mentions `y`, and the bulk of `big` is closed.** Full substitution
builds a tower of small frames around one repeated closed subterm. Stage 1
names that subterm once. The open frame is copied once per application.
The ink is `|closed part| + O(n · |frame|)`. If the frame itself has ink
at least 4, stage 2 additionally replaces the tower by a single function,
and the closed part stays a stage-1 let that the function's body refers
to:

```dhall
let h = <closed part of big>
let f = λ(y : Natural) → <frame mentioning y and h>
in  λ(x : Natural) → f (f (f x))
```

**`big` mentions `y` throughout, so each frame is large and not identical
to the next frame.** This is the case stage 1 does not shrink. The
ordinary normal form is `Cⁿ[x]` with a large primitive `C`. Stage 2
replaces that tower only when the factored term is strictly smaller than
the stage-1 term. A long skeleton wins at two iterations. A shorter one
can tie at two and win only at three. Catalog entries T1 and T2 are the
concrete bodies. When the test passes, NFLB is

```dhall
let f = λ(y : Natural) → big y
in  λ(x : Natural) → f (f (f x))
```

The same term is the NFLB of the hand-expanded tower
`λ(x : Natural) → big (big (big x))`, and of the source that is already
written as `let f = λ(y : Natural) → big y in λ(x : Natural) → f (f (f x))`,
because all three have the same ordinary normal form. The procedure in
this ADR obtains that result by normalizing fully and then factoring. It
does not skip the β-steps. An implementation may avoid allocating the
expanded tower, but only by returning this same term. A body that fails
the ink test is left expanded; "large" is not a separate rule. Catalog
entries T1 and T3 are the passing case, T2 is the tie that stays expanded,
and T4 is the constant function, which collapses instead of staying a
tower.

Keeping the source `let` during evaluation, and refusing to β-reduce a
neutral application, would accept the compact source and reject the
hand-expanded tower. That pair is β-equal, so a rule that distinguished
them cannot be the definition of the normal form.

**Each step is a different function.** `f (g (h x))` with three unrelated
large bodies has no primitive context of depth `≥ 2`. Stage 2 leaves it
alone. If the source was a chain of distinct bindings, the normal form
keeps one copy of each body and no more. That is the corner that stays
large, and it is large because the bodies are different, not because one
body was copied.

### Ordering and the canonical spelling

At each scope the block is the set of stage-1 and stage-2 lets whose scope
is that point. Order the block by dependence: if the right-hand side of
`x` refers to `y`, then `y` is bound outside `x`. The dependence graph is
acyclic because every right-hand side is a subterm of the ordinary normal
form, or a context taken from it, and those are smaller than the term they
are lifted from. When several bindings are eligible, emit the one whose
first occurrence in the preorder of `α(NF(e))` is earliest. Preorder is
parent before children, and children left to right in today's canonical
field order.

The stored spelling is `α` of that term, today's `_` convention, applied
after the structure is fixed. The readable names in the examples above are
not part of the normal form. Two NFLBs that differ only by binder names
are the same normal form; the `_` spelling is the representative used for
comparison and, if a later decision says so, for hashing.

### Worked stage-1 examples

Closed term used twice under a lambda, ink well above 4. The free-binder
set is empty, so the let is at the root:

```dhall
-- α(NF)
λ(_ : Natural) → [ <big>, <big> ]

-- NFLB
let _ = <big> in λ(_ : Natural) → [ _, _ ]
```

Duplicated open term. The innermost free binder is the lambda, so the let
stays in its body. `[_, 0, 1]` has ink 6, and the literals occur only
twice, so they stay inlined (`c = 2`, `m = 2`):

```dhall
-- α(NF)
λ(_ : Natural) → [ [_, 0, 1], [_, 0, 1] ]

-- NFLB
λ(_ : Natural) → let _ = [_, 0, 1] in [_, _]
```

The same open pattern under two identical lambdas is one closed function.
The arithmetic, including the literals that then occur four times, is S14.
`x + x` is not this example. Its rendered ink is 3, two copies do not
satisfy `3 > 3`, and no let is introduced. Open patterns under two
lambdas that are not α-equal stay as two inner lets; see S12.

Two copies of `λ(_ : Natural) → _` stay written out (`c = 3`, `m = 2`).
Three copies are kept (`6 > 4`).

### How NFLB is computed

The production normalizer computes `⇝` without allocating `NF(e)`. The
expanded β-normal form is not built as a tree and is not held as an
intermediate. This is a requirement. A test may expand a catalog-sized
term, run `Share` and `Factor` on that term, and check that the α-normal
result matches the production normalizer. That oracle is not on the path
that serves `normalize`, the semantic hash, or the cache.

Old integrity hashes do not have to verify, and old semantic-cache
payloads do not have to be read back as the current normal form. There is
therefore one evaluation path. The normalizer does not also build the
let-free β-normal form in order to compare it with those old bytes.

Normalization-by-evaluation stays the engine for β-redexes and builtins.
Evaluating a `let` extends the environment with one thunk for the
right-hand side. Judgmental equality compares values, so it sees the thunk
rather than a piece of syntax. Quoting is the part that changes. Quote
records each nominal value once, keyed by the value together with the
binder spine it is under. The same de Bruijn pattern under two different
lambdas is two nodes. Multiplicity is the number of references to that
thunk. When the ink rules keep the value, the quoted syntax has a variable
at each use and one `let` at `scope`. When they keep an iteration, the
quoted syntax has the application spine and one copy of the λ. Pasting a
thunk's body into the syntax at every use is not part of quoting.

The value domain does not remember an arbitrary source `let`. Two inputs
in the same β-class can arrive as different thunk graphs. Quote emits the
`let`s that the ink rules select for that class, so both graphs produce
the same NFLB.

A source binding `let x = a in b` is processed as follows.

1. `a` is normalized once, to NFLB.
2. `b` is normalized with `x` free. Each use is a reference to that one
   value.
3. When every use is inert, substitution of `a` cannot fire a β-redex or
   a builtin, and the stage-1 or stage-2 ink test keeps the value, the
   output contains the canonical `let` from those rules. The right-hand
   side is stored once. A closed right-hand side is bound at the root. A
   stage-1 `let` has no type annotation. A stage-2 λ carries the type of
   the seed. The source binding's name, annotation, and position are not
   part of the normal form.
4. When the ink test rejects the value, each use is inlined. Rejection
   means the inlined term is small: rendered ink `c ≤ 3` with too few
   copies, or a single use (`m = 1`).
5. When a use is a live redex, that redex is reduced. One step of a λ
   body, with the bound variable still a variable, shows whether the frame
   simplifies. If the frame does not simplify and the scrutinee is that λ
   iterated on a seed (`n ≥ 2`), the output is the stage-2 `let` and the
   spine `f (f (… s))`, and the body is stored once. If the body ignores
   its argument, or the step builtin-reduces (for example `y + 0`), the
   tower collapses to the β-result of that step. The tower is not unrolled
   in order to discover the collapse.

A large source `let` therefore stays compact exactly when
`Factor(Share(α(NF(e))))` contains a `let` for that value. A hand-expanded
tower is recognized as an iteration while it is read. The normalizer does
not allocate a second copy of it.

`Dhall.Core.CSE` is a printer. It ranks candidates by pretty-printed size,
it extracts one `let` at a time, and a `let` it introduces is not the
normal form. NFLB's stage 1 uses constructor ink and a simultaneous
decision from multiplicities. Stage 2 has no counterpart in that printer.

## Judgment form

This is the same definition as the prose above, written in the notation of
`dhall-lang/standard/beta-normalization.md`. The arrow `⇥` remains ordinary
β-normalization. The arrow `↦` remains α-normalization. Substitution
`e[x ≔ a]` and shift `↑(d, x, m, e)` are the operations defined in
`substitution.md` and `shift.md`. The new judgment is `t₀ ⇝ t₁`: `t₁` is
the NFLB of `t₀`.

The β-rules for `let` and for application are unchanged. In particular the
standard still says:


    ↑(1, x, 0, a₀) = a₁
    b₀[x ≔ a₁] = b₁
    ↑(-1, x, 0, b₁) = b₂
    b₂ ⇥ b₃
    ─────────────────────
    let x = a₀ in b₀ ⇥ b₃


    f ⇥ λ(x : A) → b₀
    ↑(1, x, 0, a₀) = a₁
    b₀[x ≔ a₁] = b₁
    ↑(-1, x, 0, b₁) = b₂
    b₂ ⇥ b₃
    ──────────────────────
    f a₀ ⇥ b₃


`⇝` names the NFLB of a finished `⇥` result. The derivation mentions that
β-normal term because the result is a function of the β-class. The machine
in [How NFLB is computed](#how-nflb-is-computed) produces the final term
without constructing it. `⇝` does not replace the β-rules, and it does not
fire a source `let` by a different β-step. A source `let` that survives in
the output survives because `Share` or `Factor` keeps that value.

### NFLB


    t₀ ⇥ t₁
    t₁ ↦ t₂
    t₂ ▹ t₃
    t₃ ◃ t₄
    t₄ ↦ t₅
    ────────
    t₀ ⇝ t₅


The last `↦` is what spells every binder as `_`.

### `▹`

Stage 1 is a function of the following form:

    t₀ ▹ t₁

... where:

* `t₀` is an expression already in αβ-normal form.
* `t₁` is that expression with one `let` for every nominal subterm that `keep` selects.

`t₀ ▹ t₁` holds for exactly one `t₁`. [Stage 1](#stage-1) defines `place` and the blocks. The judgment itself is concluded only by these two rules:


    y₁ = a₁, …, yₙ = aₙ is the block at ●, in that order, and n ≥ 1
    place(t) = t₁
    ─────────────────────────────────────────────────────
    t ▹ let y₁ = a₁ in … in let yₙ = aₙ in t₁


    the block at ● is empty
    place(t) = t₁
    ────────────────
    t ▹ t₁

### `◃`

Stage 2 is a function of the following form:

    t₀ ◃ t₁

... where:

* `t₀` is a stage-1 expression, so a result of `▹`.
* `t₁` is that expression after each selected uniform iteration whose factored form has strictly smaller ink has been replaced by a `let`.

`t₀ ◃ t₁` holds for exactly one `t₁`. [Stage 2](#stage-2) defines `bind`, `spine`, `local`, and `pending`. `local(t)` is the term that replaces `t`, with every `let` whose scope lies inside `t` already wrapped. `pending(t)` is the set of pairs `(s, f = a)` whose `let` belongs to a scope outside `t`. The judgment itself is concluded only by these two rules:


    local(t) = t*
    the pairs in pending(t) whose scope is ●, together with the lets already at the start of t*, form the block y₁ = a₁, …, yₙ = aₙ in stage-1 order, and n ≥ 1
    t* without that leading let prefix is t₀
    ────────────────────────────────────────────────────────────────
    t ◃ let y₁ = a₁ in … in let yₙ = aₙ in t₀


    local(t) = t*
    pending(t) has no pair whose scope is ●
    t* has no leading let
    ──────────────────────
    t ◃ t*

Unfolding has the same result as `⇥`. For a stage-1 `let`, unfolding is
the standard substitution above. For a stage-2 `let`, unfolding is that
substitution followed by the β-rule for each application of the named
function. In either case:


    t₀ ⇝ t₁
    unfold(t₁) ⇥ u
    u ↦ u₁
    t₀ ⇥ t₂
    t₂ ↦ t₃
    ───────────
    u₁ = t₃


### Ink

`‖t‖` is the ink of `t`. A variable costs 1. A nullary constructor (`Type`,
`Bool`, `Natural`, and the other builtin constants) costs 1.
A `Bool` literal costs 2. A `Natural` or `Integer` literal whose payload is
`v` costs `1 + max(1, ⌈log₂(1 + |v|)⌉)`. A `Double` literal costs 4.
A `Date`, `Time`, or `TimeZone` literal costs 1.
A chunk-free `Text` literal costs 1 plus its character length. With
interpolations, add the ink of each interpolated expression and do not add
a further node per chunk. A `Bytes` literal costs 1 plus its byte length.
Every other constructor costs 1 plus the ink of its rendered children:


    ──────────
    ‖x@n‖ = 1


    ────────────────────────────  ; φ nullary, not a literal
    ‖φ‖ = 1


    ────────────────────────────────────────────────────  ; v a Natural or Integer
    ‖v‖ = 1 + max(1, ⌈log₂(1 + |v|)⌉)


    ──────────────
    ‖Double‖ = 4


    ‖tᵢ‖ = nᵢ
    ──────────────────────────────
    ‖φ(t₁, …, tₖ)‖ = 1 + n₁ + … + nₖ


    ‖A‖ = n    ‖b‖ = m
    ────────────────────────────
    ‖λ(x : A) → b‖ = 1 + n + m


    ‖a‖ = n    ‖b‖ = m
    ───────────────────────────────
    ‖let x = a in b‖ = 1 + n + m


### Nominal subterms and multiplicity

Work only with a term `t` that is already in αβ-normal form. Give every
binder in `t` a distinct identity, in left-to-right preorder. A variable
leaf is labeled by the binder identity it resolves to, not by the raw index
`x@n`. Record fields stay in the order `⇥` already canonicalizes.

`t|_p` is the subterm at position `p`. Two positions satisfy `p ≃ₜ q` when
the subtrees are equal as constructor trees and corresponding free
variables resolve to the same binder identity. A de Bruijn pattern under
two different lambdas does not satisfy `≃ₜ`. The whole closed lambda can.

`#(u, t)` is the number of positions `p` such that `t|_p ≃ₜ u`:


    ──────────────────────────────────────────────
    #(u, t) = |{ p | t|_p ≃ₜ u }|


The root occurs once, so `#(t, t) = 1`.

### Keep or write out

`c(u, t)` is the rendered ink of the nominal subterm `u` inside `t`. It is
defined only after `keep` or `inline` has been decided for every proper
nominal subterm of `u`. A kept child contributes a variable. An inlined
child contributes its own rendered ink.


    keep(uᵢ, t)
    ─────────────
    d(uᵢ, t) = 1


    inline(uᵢ, t)
    ─────────────────
    d(uᵢ, t) = c(uᵢ, t)


    u is a variable, literal, or nullary constructor
    ────────────────────────────────────────────────
    c(u, t) = ‖u‖


    u = φ(u₁, …, uₖ)
    d(uᵢ, t) = dᵢ
    ─────────────────────────────
    c(u, t) = 1 + d₁ + … + dₖ


    #(u, t) = m
    c(u, t) = c
    (m − 1) · c > m + 1
    ─────────────────────
    keep(u, t)


    #(u, t) = m
    c(u, t) = c
    (m − 1) · c ≤ m + 1
    ─────────────────────
    inline(u, t)


### Where a kept subterm is bound

`FV(u)` is the set of binder identities free in `u`. `●` is the root.


    FV(u) = ∅
    ─────────────
    scope(u) = ●


    FV(u) ≠ ∅
    x is the innermost binder in FV(u)
    ───────────────────────────────────
    scope(u) = x


`x` here means the body of that binder. Every occurrence of `u` lies under
every binder in `FV(u)`, and those binders are nested, so the innermost one
exists and covers every occurrence.

A variable that no binder in `t` binds is not a binder identity. It is not
a member of `FV(u)`. A duplicated subterm that mentions only such variables
has empty `FV` and is bound at the root, and the right-hand side may still
mention them.

### Stage 1

These rules define `t ▹ t₁`.

`place(u)` is the image of a subterm. A kept subterm becomes the variable
of its `let`. An inlined subterm keeps its constructor. Entering a binder
emits the block for that binder at the start of the body. `rhs(u)` is the
image used as the right-hand side, which is `place` of the children rather
than `place` of `u` itself.


    keep(u, t)
    ───────────────  ; x is the name chosen for u
    place(u) = x


    inline(u, t)
    u = λ(x : A) → b
    place(A) = A₁
    body(x, b) = b₁
    ────────────────────────────────
    place(u) = λ(x : A₁) → b₁


    inline(u, t)
    u = ∀(x : A) → B
    place(A) = A₁
    body(x, B) = B₁
    ────────────────────────────────
    place(u) = ∀(x : A₁) → B₁


    inline(u, t)
    u = φ(u₁, …, uₖ)    ; φ is not λ or ∀
    place(uᵢ) = vᵢ
    ─────────────────────────────────────
    place(u) = φ(v₁, …, vₖ)


    keep(u, t)
    u = λ(x : A) → b
    place(A) = A₁
    body(x, b) = b₁
    ────────────────────────────────
    rhs(u) = λ(x : A₁) → b₁


    keep(u, t)
    u = ∀(x : A) → B
    place(A) = A₁
    body(x, B) = B₁
    ────────────────────────────────
    rhs(u) = ∀(x : A₁) → B₁


    keep(u, t)
    u = φ(u₁, …, uₖ)    ; φ is not λ or ∀
    place(uᵢ) = vᵢ
    ──────────────────────────
    rhs(u) = φ(v₁, …, vₖ)


The block at scope `s` is the kept subterms whose scope is `s`, written
`y₁ = a₁, …, yₙ = aₙ` with `aᵢ = rhs(uᵢ)`. Order that block as follows.
`pos(u)` is the least preorder index of an occurrence of `u` in `t`.
Preorder is parent before children, children left to right.


    the rendered rhs of u refers to v
    ─────────────────────────────────
    v precedes u


    neither refers to the other
    pos(u) < pos(v)
    ─────────────────
    u precedes v


Emit a binding only when every binding it refers to has already been
emitted. If several are eligible, emit the one with the least `pos`.


    y₁ = a₁, …, yₙ = aₙ is the block at x, in that order, and n ≥ 1
    place(b) = b₁
    ────────────────────────────────────────────────────────────
    body(x, b) = let y₁ = a₁ in … in let yₙ = aₙ in b₁


    the block at x is empty
    place(b) = b₁
    ────────────────────────
    body(x, b) = b₁


The two rules that conclude `t ▹ t₁` are in the definition of [`▹`](#▹). Stage-1 lets have no type annotation.

### Stage 2

These rules define `bind`, `spine`, `local`, and `pending`. The rules that conclude `t ◃ t₁` are in the definition of [`◃`](#◃).

A uniform context is a β-normal term `B` together with a variable `y` that
occurs free in `B` at least once. Filling every free `y` with the same term
uses the standard capture-avoiding substitution:


    ↑(1, y, 0, s) = s₁
    B[y ≔ s₁] = B₁
    ↑(-1, y, 0, B₁) = C¹[s]


    ────────────
    C⁰[s] = s


    Cᵏ[s] = sₖ
    C¹[sₖ] = sₖ₊₁
    ──────────────
    Cᵏ⁺¹[s] = sₖ₊₁


The application spine is right-nested, as in `f (f (f x))`:


    ─────────────
    y¹(s) = y s


    yᵏ(s) = sₖ
    ──────────────────
    yᵏ⁺¹(s) = y sₖ


`(C, s, n)` decomposes `t` when the iteration reproduces `t`. It is
primitive when the context is not itself an iteration, and maximal when the
seed is not one more step of the same context. Stage-1 variables count as
ordinary variables: they belong to the skeleton, not to the hole.


    n ≥ 2
    Cⁿ[s] = t
    ─────────────────────────
    (C, s, n) decomposes t


    there is no D and k ≥ 2 such that C¹[z] = Dᵏ[z] for a fresh z
    ─────────────────────────────────────────────────────────────
    C is primitive


    s is not of the form C¹[s₁]
    ───────────────────────────
    (C, s, n) is maximal


If several primitive maximal decompositions remain, select one, written
`(C, s, n) ⊳ t`:


    (C, s, n) is a primitive maximal decomposition of t
    n is the greatest such depth
    B has the fewest free occurrences of y among those
    the preorder indices of those occurrences are lex-smallest
    ───────────────────────────────────────────────────────────
    (C, s, n) ⊳ t


The type of the hole is the type of the seed under today's type inference,
in the context of the surrounding α-normal form. Every iterate has that
same type.


    (C, s, n) ⊳ t
    Γ ⊢ s : A
    B ▹ B₀
    B₀ ◃ B₁
    s ◃ s₁
    ‖let f = λ(y : A) → B₁ in fⁿ(s₁)‖ < ‖t‖
    ────────────────────────────────────────
    bind(t) = f = λ(y : A) → B₁
    spine(t) = fⁿ(s₁)


`f` and `y` are distinct. The `let` carries no annotation. The λ does.
`‖t‖` on the last premise is the ink of the stage-1 term at this
occurrence. Committing a tower does not also factor an inner iterate of
that same context. The seed is still factored, which is the premise
`s ◃ s₁`.

`local` and `pending` are defined by the following rules. The first one
is the commit. The others apply only when `bind(t)` is not defined.


    bind(t) = f = λ(y : A) → B
    spine(t) = sₚ
    scope(λ(y : A) → B) = s
    ────────────────────────────────────────
    local(t) = sₚ
    pending(t) = { (s, f = λ(y : A) → B) }


    bind(t) is not defined
    t is a variable, a literal, or a nullary constructor
    ────────────────────────────────────────────────────
    local(t) = t
    pending(t) = ∅


    bind(t) is not defined
    t = let x = a in b
    local(a) = a₁
    local(b) = b₁
    ──────────────────────────────────
    local(t) = let x = a₁ in b₁
    pending(t) = pending(a) ∪ pending(b)


    bind(t) is not defined
    t = λ(x : A) → b
    local(A) = A₁
    local(b) = b₁
    the pairs in pending(A) ∪ pending(b) whose scope is x, together with the lets already at the start of b₁, form the block y₁ = a₁, …, yₙ = aₙ in stage-1 order, and n ≥ 1
    b₁ without that leading let prefix is b₀
    ────────────────────────────────
    local(t) = λ(x : A₁) → let y₁ = a₁ in … in let yₙ = aₙ in b₀
    pending(t) = (pending(A) ∪ pending(b)) minus the pairs whose scope is x


    bind(t) is not defined
    t = λ(x : A) → b
    local(A) = A₁
    local(b) = b₁
    no pair in pending(A) ∪ pending(b) has scope x, and b₁ has no leading let
    ────────────────────────────────
    local(t) = λ(x : A₁) → b₁
    pending(t) = pending(A) ∪ pending(b)


    bind(t) is not defined
    t = ∀(x : A) → B
    local(A) = A₁
    local(B) = B₁
    the pairs in pending(A) ∪ pending(B) whose scope is x, together with the lets already at the start of B₁, form the block y₁ = a₁, …, yₙ = aₙ in stage-1 order, and n ≥ 1
    B₁ without that leading let prefix is B₀
    ────────────────────────────────
    local(t) = ∀(x : A₁) → let y₁ = a₁ in … in let yₙ = aₙ in B₀
    pending(t) = (pending(A) ∪ pending(B)) minus the pairs whose scope is x


    bind(t) is not defined
    t = ∀(x : A) → B
    local(A) = A₁
    local(B) = B₁
    no pair in pending(A) ∪ pending(B) has scope x, and B₁ has no leading let
    ────────────────────────────────
    local(t) = ∀(x : A₁) → B₁
    pending(t) = pending(A) ∪ pending(B)


    bind(t) is not defined
    t = φ(t₁, …, tₖ)    ; φ is not let, λ, or ∀
    local(tᵢ) = vᵢ
    ──────────────────────────────────
    local(t) = φ(v₁, …, vₖ)
    pending(t) = pending(t₁) ∪ … ∪ pending(tₖ)


The two rules that conclude `t ◃ t₁` are in the definition of [`◃`](#◃). They insert every pending binding whose scope is `●` into the root block and order that block again. The final `↦` of the NFLB judgment then renames every binder to `_`.

## Catalog

These are the terms a test suite should pin down. Names in the expected
terms are readable. A test compares `α(NFLB(source))` with `α(expected)`.
Several sources in one entry must produce that same term. `NF` means
today's full normalization, written only where it differs from the source.

Ink used below, from the rules in this ADR:

- `0` and `1` cost 2. `2` and `3` cost 3. `4` through `7` cost 4. `8` and
  `9` cost 5.
- A list or an application or `+` costs 1 plus its children.
- `λ(y : Natural) → b` costs `2 + ‖b‖`.
- A `let` costs `1 + ‖rhs‖ + ‖body‖`.
- A kept child contributes 1 to its parent. Multiplicity is counted on the
  ordinary normal form, before lets are inserted. The keep test is then
  applied bottom-up, so a parent's rendered ink depends on which children
  were kept.

### Stage 1, where NFLB differs from today's normal form

**S1. Two copies of a closed list.** `[0, 1]` costs 5 and occurs twice.
The literals occur twice and cost 2, so they are not kept.

```dhall
-- source, already in NF
[ [0, 1], [0, 1] ]

-- NFLB
let p = [0, 1] in [p, p]
```

**S2. Repeated leaves are kept and the pair is then too small.** `1` occurs
four times and costs 2, so it is kept (`6 > 5`). Each `[1, 1]` then has
rendered ink 3 and occurs twice, and `3 > 3` fails.

```dhall
-- source
[ [1, 1], [1, 1] ]

-- NFLB
let n = 1 in [ [n, n], [n, n] ]
```

Today's normal form is the source. The let is the whole difference.

**S3. Three copies of a small literal are not enough; four are.** `1` costs
2. At multiplicity 3, `4 > 4` fails. At multiplicity 4, `6 > 5` holds.

```dhall
-- source A, NFLB is the source
[1, 1, 1]

-- source B
[1, 1, 1, 1]

-- NFLB of B
let n = 1 in [n, n, n, n]
```

**S4. Identity threshold.** `λ(z : Natural) → z` costs 3.

```dhall
-- source A, NFLB is the source
[ λ(z : Natural) → z, λ(z : Natural) → z ]

-- source B
[ λ(z : Natural) → z, λ(z : Natural) → z, λ(z : Natural) → z ]

-- NFLB of B
let id = λ(z : Natural) → z in [id, id, id]
```

**S5. One use of a large term introduces no let.**

```dhall
-- source and NFLB
λ(x : Natural) → [0, 1, 2, 3]
```

**S6. A source let used once is substituted, as today.**

```dhall
-- source
let t = [0, 1] in [t]

-- NF and NFLB
[ [0, 1] ]
```

**S7. A source let used twice agrees with sharing the expanded term.**
This source and the source of S1 have the same NFLB.

```dhall
-- source
let t = [0, 1] in [t, t]

-- NFLB
let p = [0, 1] in [p, p]
```

**S8. Builtins run before sharing.** `1 + 1` becomes `2`, which costs 3.
Two copies are not kept (`3 > 3` fails). Three copies are kept.

```dhall
-- source A
let t = 1 + 1 in [t, t]

-- NF and NFLB
[2, 2]

-- source B
let t = 1 + 1 in [t, t, t]

-- NFLB
let n = 2 in [n, n, n]
```

**S9. A dead branch disappears before sharing.**

```dhall
-- source
let t = [0, 1] in if True then [t, t] else [t]

-- NFLB
let p = [0, 1] in [p, p]
```

**S10. List append runs before sharing.**

```dhall
-- source
let p = [0, 1] in [p, p] # [ [0, 1] ]

-- NFLB
let p = [0, 1] in [p, p, p]
```

**S11. Closed duplicate under a lambda floats to the root.**

```dhall
-- source
λ(x : Natural) → [ "hello", "hello" ]

-- NFLB
let s = "hello" in λ(x : Natural) → [s, s]
```

`"hello"` costs `1 + 5`. The same pattern with one copy,
`λ(x : Natural) → [ "hello" ]`, stays unchanged.

**S12. Open duplicates stay under their binder, and are not merged across
different binders.** The two lambdas are not α-equal. `[x, 0, 1]` under
the first binder is a different node from `[x, 0, 1]` under the second,
and each of those nodes occurs twice, so each lambda gets its own let.
`0` and `1` are closed and occur four times in total, so they are hoisted
once, to the root. `2` occurs once and stays inlined. S13 is the negative
case where each open list occurs only once.

```dhall
-- source
[ λ(x : Natural) → [ [x, 0, 1], [x, 0, 1] ]
, λ(x : Natural) → [ [x, 0, 1], [x, 0, 1], 2 ]
]

-- NFLB
let z = 0
let o = 1
in  [ λ(x : Natural) → let t = [x, z, o] in [t, t]
    , λ(x : Natural) → let t = [x, z, o] in [t, t, 2]
    ]
```

**S13. The same de Bruijn shape under two different binders is not one
let.** The outer `[x, 0, 1]` and the inner `[x, 0, 1]` mention different
`x`s. Each occurs once.

```dhall
-- source and NFLB
λ(x : Natural) → [ [x, 0, 1], λ(x : Natural) → [x, 0, 1] ]
```

**S14. Two α-equal closed functions become one let, with the open let
inside the function.** The list occurs four times in the tree (twice in
each copy). `0` and `1` therefore occur four times and are kept, and the
list's rendered ink falls to 4, which is still enough to keep it. The
function's rendered ink is then 5, it occurs twice, and `5 > 3` holds.

```dhall
-- source
[ λ(x : Natural) → [ [x, 0, 1], [x, 0, 1] ]
, λ(y : Natural) → [ [y, 0, 1], [y, 0, 1] ]
]

-- NFLB
let z = 0
let o = 1
let f = λ(x : Natural) → let t = [x, z, o] in [t, t]
in  [f, f]
```

**S15. Scope and dependence.** `[0, 1]` is closed and floats out. The list
that mentions `x` stays under the lambda. `2` occurs twice and costs 3, so
`3 > 3` fails and it stays in the inner list. Rendered ink of
`[p, x, 2]` is 6.

```dhall
-- source
λ(x : Natural) → [ [ [0, 1], x, 2 ], [ [0, 1], x, 2 ] ]

-- NFLB
let p = [0, 1]
in  λ(x : Natural) → let q = [p, x, 2] in [q, q]
```

**S16. Dependence beats raw position.** The pair is seen first in preorder,
and it contains `[0, 1]`. `[0, 1]` is emitted first because the pair is
not eligible until that binding exists. `0` and `1` occur three times and
cost 2, so `4 > 4` fails and they stay inside `p`. `2` occurs twice and
costs 3, so it stays inside `q`. `q` has rendered ink 5.

```dhall
-- source
[ [ [0, 1], 2 ], [0, 1], [ [0, 1], 2 ] ]

-- NFLB
let p = [0, 1]
let q = [p, 2]
in  [q, p, q]
```

**S17. First-occurrence order for independent lets.** `[2, 3]` is the
leftmost duplicate. `2` and `3` cost 3 and occur twice, so they are not
kept. Both lists have ink 7.

```dhall
-- source
[ [2, 3], [0, 1], [2, 3], [0, 1] ]

-- NFLB
let a = [2, 3]
let b = [0, 1]
in  [a, b, a, b]
```

**S18. A duplicated function type.** The domain record costs 3 and occurs
twice, so it is not kept. `[0, 1]` is kept. The arrow then has rendered
ink 5 and is kept. `A → B` is `∀(_ : A) → B`.

```dhall
-- source
[ { x : Natural, y : Natural } → [0, 1]
, { x : Natural, y : Natural } → [0, 1]
]

-- NFLB
let p = [0, 1]
let f = { x : Natural, y : Natural } → p
in  [f, f]
```

**S19. Record fields.** Same sharing as S1, inside a record. Field order
stays `a` then `b`.

```dhall
-- source
let p = [0, 1] in { a = p, b = p }

-- NFLB
let p = [0, 1] in { a = p, b = p }
```

**S20. Projection drops the unused duplicate before sharing.**

```dhall
-- source
let r = { a = [0, 1], b = [0, 1] } in r.a

-- NF and NFLB
[0, 1]
```

**S21. An unused binding disappears.**

```dhall
-- source
let t = [0, 1] in 2

-- NF and NFLB
2
```

**S22. Bytes above the threshold.** `0x"ffffff"` has ink `1 + 3 = 4` and
occurs twice, so it is kept. `0x"ffff"` has ink 3 and two copies stay
written out.

```dhall
-- source
[ 0x"ffffff", 0x"ffffff" ]

-- NFLB
let b = 0x"ffffff" in [b, b]
```

**S23. Nested binders that disagree are not one node.** `λ(x) → λ(y) → x`
and `λ(x) → λ(y) → y` are not α-equal, and neither are
`∀(a : Type) → ∀(list : Type) → a → list → list` and
`∀(a : Type) → ∀(list : Type) → list → a → list`. Each occurs once, so
no `let` is introduced. Sharing inside one of them must not rewrite the
other. S14 is the case that does merge: the two functions are α-equal.

```dhall
-- source and NFLB
[ λ(x : Natural) → λ(y : Natural) → x
, λ(x : Natural) → λ(y : Natural) → y
]

-- source and NFLB
[ ∀(a : Type) → ∀(list : Type) → a → list → list
, ∀(a : Type) → ∀(list : Type) → list → a → list
]
```

### Stage 1, where a repeated subterm still produces today's normal form

**N1. Two copies of `True`.** Treat `True` as a literal of ink 2. Two
copies fail `2 > 3`. Four copies are the S3 pattern and would be kept.
The source here is the normal form:

```dhall
[True, True]
```

**N2. Two additions.** `x + x` costs 3. Two copies fail `3 > 3`.

```dhall
-- source and NFLB
λ(x : Natural) → [x + x, x + x]
```

**N3. Identity applied under a lambda is β-reduced, not preserved.**

```dhall
-- source
λ(x : Natural) → (λ(y : Natural) → y) x

-- NF and NFLB
λ(x : Natural) → x
```

### Stage 2, uniform iterations

Write `Step` for this body, whose six literals are closed and distinct:

```dhall
λ(y : Natural) → (((((y + 4) + 5) + 6) + 7) + 8) + 9
```

Each literal occurs once per iteration. At two or more iterations every
literal is kept (`4` through `7` cost 4, `8` and `9` cost 5). After that,
one iteration of the skeleton has rendered ink 13. A second iteration adds
12. The four cheaper literal-lets cost 5 each and the two dearer ones cost
6 each, so the six lets add 32.

**T1. Two iterations of `Step` are factored.** Stage-1 ink of the tower is
`13 + 12 + 32 = 57`. The factored term costs `32 + 21 = 53` (the lambda
costs 15, two applications cost 5, the `let` around them costs 1). `53 < 57`,
so the tower is replaced. These three sources have that NFLB:

```dhall
-- source A, already compact
let f = Step in λ(x : Natural) → f (f x)

-- source B, the many_f shape
let many_f =
      λ(f : Natural → Natural) → λ(x : Natural) → f (f x)
let f = Step
in  many_f f

-- source C, hand-expanded
λ(x : Natural) →
  let f = Step in f (f x)
```

Source C is the same term as A. The hand-expanded form with the body
written out twice is the ordinary normal form of A before stage 2. All of
them produce:

```dhall
let n4 = 4
let n5 = 5
let n6 = 6
let n7 = 7
let n8 = 8
let n9 = 9
let step =
      λ(y : Natural) → (((((y + n4) + n5) + n6) + n7) + n8) + n9
in  λ(x : Natural) → step (step x)
```

The body is not copied. The literals are lifted because each occurs twice
in the ordinary normal form. The result is therefore not textually the
source `let`; it is that `let` plus one binding per repeated numeral.

**T2. Two iterations of a shorter skeleton tie and stay expanded.** Use

```dhall
λ(y : Natural) → (((y + 4) + 5) + 6) + 7
```

All four literals cost 4 and are kept. One rendered frame costs 9, the
second adds 8, and four literal-lets add 20. Stage-1 ink is
`9 + 8 + 20 = 37`. The factored term also costs 37. The test is strict, so
stage 2 does not fire:

```dhall
-- source
let f =
      λ(y : Natural) → (((y + 4) + 5) + 6) + 7
in  λ(x : Natural) → f (f x)

-- NFLB
let n4 = 4
let n5 = 5
let n6 = 6
let n7 = 7
in  λ(x : Natural) →
      (((((((x + n4) + n5) + n6) + n7) + n4) + n5) + n6) + n7
```

**T3. Three iterations of that shorter skeleton do factor.** A third frame
adds another 8, so stage-1 ink is 45. The factored spine of three
applications costs 7, the lambda costs 11, and its `let` brings that
subterm to 19. With the same 20 from the literal-lets, the factored term
costs 39. `39 < 45`. The compact source, the `many_f` source with three
applications, and the fully substituted tower all produce:

```dhall
let n4 = 4
let n5 = 5
let n6 = 6
let n7 = 7
let step = λ(y : Natural) → (((y + n4) + n5) + n6) + n7
in  λ(x : Natural) → step (step (step x))
```

**T4. A constant function collapses. The tower is not preserved.**

```dhall
-- source
let f = λ(y : Natural) → 0
in  λ(x : Natural) → f (f (f x))

-- NF and NFLB
λ(x : Natural) → 0
```

**T5. Identity collapses the same way.**

```dhall
-- source
let f = λ(y : Natural) → y
in  λ(x : Natural) → f (f (f x))

-- NF and NFLB
λ(x : Natural) → x
```

**T6. A single application is fully substituted.** One iteration is not a
decomposition (`n ≥ 2` fails). The literals occur once and are not kept.

```dhall
-- source
let f = Step in λ(x : Natural) → f x

-- NFLB
λ(x : Natural) → (((((x + 4) + 5) + 6) + 7) + 8) + 9
```

**T7. The seed need not be the bound variable.** Three iterations of the
short skeleton around `x + 8`, which is not itself one step of that
skeleton. `8` occurs once in the seed and three times? No: `8` is not in
the skeleton, so it occurs once. The skeleton literals still occur three
times and are kept. The factored spine ends in `x + 8`.

```dhall
-- source
let f =
      λ(y : Natural) → (((y + 4) + 5) + 6) + 7
in  λ(x : Natural) → f (f (f (x + 8)))

-- NFLB
let n4 = 4
let n5 = 5
let n6 = 6
let n7 = 7
let step = λ(y : Natural) → (((y + n4) + n5) + n6) + n7
in  λ(x : Natural) → step (step (step (x + 8)))
```

The ink comparison is the T3 comparison on the tower, plus one `+ 8` on
both sides, so the same strict win remains.

**T8. A multi-hole body is shared by stage 1, and stage 2 still wins at
three iterations.** `C[y] = (y + y) + 4`. The ordinary normal form of
`C³[x]` is a binary tree of additions. `x + x` occurs four times and costs
3, so it is kept. `4` occurs seven times and is kept. The first iterate
then has rendered ink 3 and occurs four times, so it is kept. The second
iterate has rendered ink 5 and occurs twice, so it is kept as well. With
the outer lambda and with `x + x` under that lambda, stage-1 ink is 26.
The factored term costs 20. `20 < 26`.

```dhall
-- source
let f = λ(y : Natural) → (y + y) + 4
in  λ(x : Natural) → f (f (f x))

-- NFLB
let four = 4
let f = λ(y : Natural) → (y + y) + four
in  λ(x : Natural) → f (f (f x))
```

At two iterations the same body stays at stage 1. `x + x` occurs only
twice and costs 3, so it is not kept. Stage-1 ink of the whole term is 18.
The factored term costs 20. `four` is closed and floats to the root. The
binding of `(x + x) + four` mentions `x`, so it stays under the lambda.

```dhall
-- source
let f = λ(y : Natural) → (y + y) + 4
in  λ(x : Natural) → f (f x)

-- NFLB
let four = 4
in  λ(x : Natural) → let t = (x + x) + four in (t + t) + four
```

**T9. The iteration mentions an outer variable, so its let does not float
past that variable.** Closed literals still do. This is three iterations
of `(((y + 4) + 5) + 6) + z`. Replacing the literal `7` in T3 by the
variable `z` does not change the rendered frame ink, so the T3 win still
holds.

```dhall
-- source
λ(z : Natural) →
  let f =
        λ(y : Natural) → (((y + 4) + 5) + 6) + z
  in  λ(x : Natural) → f (f (f x))

-- NFLB
let n4 = 4
let n5 = 5
let n6 = 6
in  λ(z : Natural) →
      let step = λ(y : Natural) → (((y + n4) + n5) + n6) + z
      in  λ(x : Natural) → step (step (step x))
```

**T10. Distinct steps are not an iteration.** Each body occurs once. There
is no `let`, and the term is today's normal form. This is the corner that
stays large when each body is large.

```dhall
-- source and NFLB
λ(x : Natural) →
  (λ(y : Natural) → y + 4)
    ((λ(y : Natural) → y + 5)
      ((λ(y : Natural) → y + 6) x))
```

which normalizes to `(((x + 6) + 5) + 4)`, already fully substituted.

**T12. An independent stage-1 let and stage-2 let share one block.** The
long step iterated twice on `0` is the T1 tower. `[0, 1]` does not occur
in that tower, and the step does not mention the pair, so neither binding
refers to the other. The block is ordered by first preorder occurrence in
`α(NF)`, not by which pass created the binding. The pair-first source
binds `p` first. The tower-first source binds the step first, after the
literals the step depends on.

```dhall
-- source A, pair first
[ [0, 1]
, let f = λ(y : Natural) → (((((y + 4) + 5) + 6) + 7) + 8) + 9
  in  f (f 0)
, [0, 1]
, let f = λ(y : Natural) → (((((y + 4) + 5) + 6) + 7) + 8) + 9
  in  f (f 0)
]

-- NFLB of A
let p = [0, 1]
let n4 = 4
let n5 = 5
let n6 = 6
let n7 = 7
let n8 = 8
let n9 = 9
let step = λ(y : Natural) → (((((y + n4) + n5) + n6) + n7) + n8) + n9
in  [p, step (step 0), p, step (step 0)]

-- source B, tower first
[ let f = λ(y : Natural) → (((((y + 4) + 5) + 6) + 7) + 8) + 9
  in  f (f 0)
, [0, 1]
, let f = λ(y : Natural) → (((((y + 4) + 5) + 6) + 7) + 8) + 9
  in  f (f 0)
, [0, 1]
]

-- NFLB of B
let n4 = 4
let n5 = 5
let n6 = 6
let n7 = 7
let n8 = 8
let n9 = 9
let step = λ(y : Natural) → (((((y + n4) + n5) + n6) + n7) + n8) + n9
let p = [0, 1]
in  [step (step 0), p, step (step 0), p]
```

**T11. A neutral argument does not block builtin reduction inside a step
that does compute.** `y + 0` normalizes to `y` before any iteration is
considered, so the tower is identity and collapses as in T5.

```dhall
-- source
let f = λ(y : Natural) → y + 0
in  λ(x : Natural) → f (f x)

-- NF and NFLB
λ(x : Natural) → x
```

## Consequences

- Every β-equivalence class has one NFLB, up to α, and the `_` spelling
  picks one concrete term.
- Substituting stage-1 lets recovers today's α-normal form. Substituting
  stage-2 lets and β-reducing the resulting applications does the same.
  Judgmental equality is unchanged.
- Repeated subterms, including under lambdas, no longer blow up the
  representative. A uniform tower of one large body, applied to a neutral
  seed, is one copy of that body plus a spine of `n` applications.
- A term whose ordinary normal form has no repeated nominal subterm and no
  uniform iteration has the same ink under NFLB as under today's normal
  form. Distinct frames stay distinct.
- The semantic hash and the semantic-cache payload are the CBOR encoding of
  `⇝`. Every term that gains a `let` changes its hash. Old `sha256:` values
  are not verified, and old cache files are not read.
- `normalize` returns NFLB. The `let`s in that term are part of the normal
  form. `Dhall.Core.CSE` may still add further `let`s when `--cse` is set;
  those extra bindings are a printing choice and are not hashed.

## Limits

NFLB compresses sharing that is present in the ordinary normal form. It
does not search for the smallest term in a β-equivalence class. That
search is not a local rule and is not decidable from a size bound we can
justify. In particular:

- A tower of distinct bodies is not an iteration. Each body is written
  once, and a body that occurs only there is not shared.
- A single huge subterm that occurs once is written once. That is the
  smallest representation of that subterm in this language.
- Reduction under lambdas still runs. A `let` is reintroduced only for a
  repeated nominal subterm or a uniform iteration. A term that still
  contains an unrelated redex under a lambda is not an NFLB.
