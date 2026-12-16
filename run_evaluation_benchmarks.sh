hash=$(git rev-parse --short HEAD)
stack bench dhall:bench:evaluation --ba "+RTS -T -RTS --csv results-evaluation-$hash.csv"
