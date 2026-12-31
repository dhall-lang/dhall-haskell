% dhall (1)

# NAME

dhall - a programmable configuration language

# DESCRIPTION

**dhall** is the command-line interface to the Dhall language

# SYNOPSIS

  dhall -\-file check.dhall

  dhall -\-file error.dhall -\-explain

  dhall hash -\-file to-hash.dhall

  dhall freeze -\-file with-imports.dhall

  dhall repl

  dhall diff \'./file1.dhall' \'./file2.dhall'

  dhall type -\-quiet -\-file check-ci.dhall

# SUBCOMMANDS

**version** - Display version information

**resolve** - Resolve imports (import-free, not necessarily beta-normal)

**type** - Infer type of expression

**normalize** - Normalize an expression

**repl** - Open a REPL

**diff** - Show difference between two expressions

**hash** - Compute hash of expression

**lint** - Lint an expression, removing dead code

**tags** - Generate etags (Emacs) file

**format** - Format an expression

**freeze** - Add hashes to import statements

**encode** - Encode a Dhall expression (CBOR)

**decode** - Decode a Dhall expression

**text** - Render a Dhall expression to text

**to-directory-tree** - Convert nested record of Text into a directory

# OPTIONS

**-h** **-\-help**
:   Display help

**-\-file**
:   Name of file containing Dhall source

**-\-output**
:   Output file

**-\-annotate**
:   Add type annotation to output

**-\-alpha**
:   alpha-normalize output

**-\-no-cache**
:   Skip semantic-cache reads for hash-protected imports. Verified products are still written, and the ordinary-code disk cache (`dhall-haskell-v2/`) is still read and written.

**-\-no-remote**
:   Reject http and https imports used as code, as Text, or as Bytes, including integrity-checked cache hits. as Location, local files, and env imports are unchanged.

    This is not the same as compiling with `-f-with-http`. That Cabal flag removes the HTTP client. Nixpkgs uses it so a build can still resolve hashed URL imports from a semantic cache that Nix has already filled; a cache miss fails instead of opening a connection. `--no-remote` leaves the HTTP client linked and rejects those cache hits. as Location fetches nothing under either control.

**-v** **-\-verbose**
:   Log import resolution, type-checking, and normalization progress to stderr.

**-\-log-import**
:   Log import resolution progress to stderr.

**-\-log-typecheck**
:   Log type-checking progress to stderr.

**-\-log-nf**
:   Log normalization progress to stderr.

**-\-explain**
:   Explain error messages in detail

**-\-version**
:   Display version information

**-\-plain**
:   Disable syntax highlighting in output

**-\-ascii**
:   Format code using only ASCII syntax

**-\-max-output-size** *BYTES*
:   Cap the unstyled rendering in UTF-8 bytes for `dhall`, `type`, `normalize`,
    plain `resolve`, non-quiet `decode`, and `repl`. A truncation marker
    consumes three bytes and is omitted if it cannot fit. The trailing CLI
    newline is outside the cap. A refused CLI `--output` write leaves the
    destination unchanged. REPL `:save` serializes the complete result.

**-\-max-allocation** *BYTES*
:   Stop work after allocating this many bytes.

**-\-max-evaluation-time** *SECONDS*
:   Stop work after this many seconds. Both work limits cover type-checking,
    normalization, and rendering where applicable for `dhall`, `type`,
    `normalize`, and `repl`. For plain `resolve` and non-quiet `decode`, they
    cover rendering, including CSE. CLI import resolution and binary decoding
    happen before work limits apply.

**-\-cse**
:   Hoist repeated expressions into `let` bindings in generated output,
    when that shortens the UTF-8 rendering in the selected character set.
    Applies to `dhall`, `type`, `normalize`, plain `resolve`, non-quiet
    `decode`, and interactive `repl` output.

**-\-cse-min-size** *NODES*
:   Minimum size of a duplicate to hoist with `--cse` (default 3). The
    threshold counts expression nodes and union alternatives. For text and
    bytes literals it uses estimated printed length.

**-\-censor**
:   Hide source code from error messages

**-\-megaparsec**
:   Parse the input and every imported file with the legacy Megaparsec
    parser, bypassing the Alex lexer and Happy parser.

# EDITOR INTEGRATION

Up-to-date information on editor integration is available at:

https://docs.dhall-lang.org/howtos/Text-Editor-Configuration.html

# BUGS

Please report any bugs you may come across to
https://github.com/dhall-lang/dhall-haskell/issues.
