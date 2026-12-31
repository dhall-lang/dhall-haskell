# Code review guidelines

You are looking at a PR branch where recently some commits were made and all existing tests pass. Your goal is to perform a thoroughly critical code review of those changes.

The purpose of the changes should be described either in the PR description or in another provided document.

- Do the code changes correctly and completely implement the purpose of the PR? Are there any omissions?

- Are there any new bugs introduced by the code changes?

- Do the new unit tests completely and correctly cover the fixes and the changes?

- Is the code quality good, are there any code smells?

- Are the documentation files and the comments still current with respect to the new changes?

- In some cases a benchmark was run and results are provided. Typically the results are in dhall/results-evaluation-<shorthash>.csv for the latest commit on this branch and for previous main branch code. (Do not run the entire benchmarks yourself.) If the benchmark results were provided, analyze them - are there any significant regressions?

- Summarize the findings and propose solutions.
