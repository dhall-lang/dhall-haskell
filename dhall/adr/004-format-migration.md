# ADR 004: Semantic-hash and cache migration (DAG CBOR)

Status: accepted and shipped in this implementation. Integrity hashes and
both caches use DAG CBOR. Frozen `sha256:` imports from the tree encoding
do not match.

## Context

Switching the normative CBOR from a tree to a DAG envelope changes every
semantic hash even though expression semantics are unchanged. Old cache
entries must not be read as the new bytes.

## Decision

This implementation now ships:

- Canonical DAG CBOR as the integrity hash (`hashExpression`, freeze, CLI
  encode/decode/hash).
- Semantic-cache files in `dhall-dag-v1/`.
- Semisemantic type-cache files in `dhall-haskell-v3/`, storing the inferred
  type as DAG CBOR. `dhall-haskell-v2/` held tree CBOR and is not read.

Still outside this repository, before a language-standard release:

1. Bump the language standard version and rewrite `binary.md` / `imports.md`.
2. Recompute published semantic-hash goldens.
3. Cross-check the format with at least one independent implementation.

## Refreeze procedure

1. Install the release that emits DAG CBOR.
2. For each package or config tree: `dhall freeze --all` (or the equivalent
   recursive freeze) so import integrity checks match the new hashes.
3. Leave `~/.cache/dhall-haskell-v2` unused. Do not copy those files into
   `dhall-dag-v1` or `dhall-haskell-v3`.
4. Import and semantic-hash suites change bytes, not decoded expressions.
