# Backlog

## Now

1. Refuse what's left over after an expression: `2 3` gives 2, `2 + 3)` 5 and `(1)(2)` 1, each with
   exit code 0, as `parse_expr` never checks that it reached the end. In the same change, let the
   parser consume its token list: `List.nth` for every token takes 14 s on a sum of 40,000 numbers.
1. Say when a number doesn't fit: `4611686018427387903 + 1` gives -4611686018427387904, and a
   number too long to read says only `Error: int_of_string`. And take a unary minus: `2 - 5`
   prints -3, but `-3 + 1` is an error.
1. Light: the README says how to build ocalc, not how to use or install it: expressions as
   arguments (`ocalc '2 + 3'`) or one line at a prompt, whole numbers only (`7 / 2` is 3), and
   `brew install lkurcak/tap/ocalc` or a release's binary.
1. Release 0.1.2: `dune-project`, `ocalc.opam` and a `v0.1.2` tag, then see that `brew install
   lkurcak/tap/ocalc` has it.

## Later

- Two errors that read badly: `ocalc '1 + 1' '1 / 0'` prints the error before the 2, as stdout is
  only written out at the end, and `ocalc '2 × 3'` prints one byte of the `×`, which isn't text.

## Done

- What dune writes is committed: `ocalc.opam` has its version and the code is formatted, and CI
  checks both.
- The tests can fail: a wrong answer exits 1, and `test/cli.t` runs ocalc itself, for its
  arguments, its exit codes and every error.
- A review of ocalc: six findings, five under Later and one for the owner under Now.
