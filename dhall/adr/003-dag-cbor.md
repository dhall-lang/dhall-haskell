# ADR 003: DAG CBOR

Status: accepted. This is the semantic hash, the semantic-cache encoding, and
the `dhall encode` / `dhall decode` envelope.

## Context

The semantic integrity hash is SHA-256 of the canonical DAG CBOR of an
αβ-normal expression. A hash-consed `CoreGraph` encodes each unique node once
and refers to children by index. That replaced the legacy tree encoding, so
existing `sha256:…` imports do not match until they are refrozen.

## Decision

- Envelope: `["Dhall-DAG", 1, nodes, root]` (CBOR array, version `1`).
- Each `nodes[i]` uses the existing expression CBOR labels. Expression-valued
  fields are node references encoded as `Var "_" n` meaning `nodes[n]`.
- Canonicalization: re-intern with sharing on, then number nodes by
  depth-first postorder over canonical child order. The root is last. Bytes
  must not depend on intern sharing mode, allocation order, or arena ids.
- Child-before-parent is required: a reference `n` in node `i` must satisfy
  `n < i`. The decoder rejects empty tables, trailing data, unknown versions,
  out-of-range roots, forward/self references, and node counts above a bound.
- `hashExpression`, `dhall hash`, `dhall freeze`, and `dhall encode` /
  `dhall decode` use this envelope. `hashExpressionGraph` is SHA-256 of the
  same bytes. Node records still use the existing expression CBOR tags.
- Record, record-literal, and union fields are sorted before postorder
  numbering, so source order does not change the bytes.

## Consequences

- This repository's integrity hashes are the DAG envelope. A dhall-lang
  `binary.md` / `imports.md` change is still a separate standard update.
- Encode/decode tests compare sharing on/off bytes, round-trip denoted trees,
  stable record order, and re-interned graphs.
