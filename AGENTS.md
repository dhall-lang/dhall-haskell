# Agent instructions

These apply to every coding session in this repository.

## General

Edit files directly, do not use `python` or `sed` commands for that.

Do not run commands with unrestricted permissions.

Do not look for files on the user's computer outside the current repository and sibling directories, unless it's about $HOME/.stack or other such caches.

## Build with Stack

Build, test, and benchmark with Stack, from the repository root. `stack.yaml` there pins the compiler. Do not use Cabal or Nix for these commands. The system GHC is newer than the bounds in this project, so a Cabal build fails before it compiles.

Examples:

```bash
stack build
stack build dhall
stack test dhall:tasty --test-arguments='--pattern /Import/'
stack bench dhall:evaluation --ba '--pattern large7'
```

Do not use the option `--fast` with stack.

Benchmark targets in `dhall` include `dhall-parser`, `deep-nested-large-record`, and `evaluation`. The main test suite is `dhall:tasty`.

Stack needs its cache under `~/.stack`. If a sandboxed command cannot take the Stack lock, rerun that same command unsandboxed. Do not switch tools because of that failure.

## One Stack command at a time

Do not run two stack commands at once. Wait until the current one exits before starting the next. A chain with `&&` is fine. Two overlapping commands are not.

## Benchmarks

Run a focused benchmark, with a `--pattern` or `--ba` filter for the case you are measuring. Do not launch the full benchmark suite unless asked.

If one benchmark is still running after 3 minutes, kill it and record that it was killed. Do not leave it running in the background while other work continues. No single focused benchmark should run for more than 3 minutes.

