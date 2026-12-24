# Backlog

## Now

1. Light: release 0.1.2, which `dune-project` already says: push the `v0.1.2` tag, then see that
   `brew install lkurcak/tap/ocalc` has it.

## Later

- Two errors that read badly: `ocalc '1 + 1' '1 / 0'` prints the error before the 2, as stdout is
  only written out at the end, and `ocalc '2 × 3'` prints one byte of the `×`, which isn't text.

## Done

- The README says how to install ocalc and what it takes.
- A number or an answer that doesn't fit is an error, and there's a unary minus: `-3 + 1` is -2.
- What's left over after an expression is an error (`2 3` gave 2), and errors say what they found.
  A sum of 40,000 numbers takes 0.01 s, not 14.
- What dune writes is committed: `ocalc.opam` has its version and the code is formatted, and CI
  checks both.
- The tests can fail: a wrong answer exits 1, and `test/cli.t` runs ocalc itself, for its
  arguments, its exit codes and every error.
- A review of ocalc: six findings, five under Later and one for the owner under Now.
