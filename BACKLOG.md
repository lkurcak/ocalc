# Backlog

## Now

1. Release 0.1.3, which `dune-project` already says: merge #9, try the release workflow with a run
   that publishes nothing, push the `v0.1.3` tag, and see the formula in homebrew-tap through.

## Later

## Done

- ocalc is off the runner's `go` list, in almanac's `projects.toml`, as what it had left is done.
- An answer that can't be written is an error with exit code 1, and so is an expression that can't be
  read. An error comes after the answers before it, and names a character like `×` whole.
- The README says that the Linux binaries need glibc 2.38 or later.
- The tests catch the three wrong answers that got past them (`10 / -1`, `9 + 1` and
  `-(2305843009213693952) * 2`), and check what errors call a `+` and a `/`.
- 0.1.2 is released, since 24 Dec, and `brew install lkurcak/tap/ocalc` has it.
- A review of ocalc, its second: three findings, all under Later.
- The README says how to install ocalc and what it takes.
- A number or an answer that doesn't fit is an error, and there's a unary minus: `-3 + 1` is -2.
- What's left over after an expression is an error (`2 3` gave 2), and errors say what they found.
  A sum of 40,000 numbers takes 0.01 s, not 14.
- What dune writes is committed: `ocalc.opam` has its version and the code is formatted, and CI
  checks both.
- The tests can fail: a wrong answer exits 1, and `test/cli.t` runs ocalc itself, for its
  arguments, its exit codes and every error.
