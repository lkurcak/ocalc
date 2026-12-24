# Backlog

## Now

1. Make the tests able to fail: a wrong answer prints `✗` and `dune test` still exits 0, so CI
   passes (with `/` changed to multiply, 16 of the 35 are wrong and it's green). Exit 1 on any
   `✗`, and add what has no test: every error, and `bin/main.ml`'s arguments and exit codes.
1. Refuse what's left over after an expression: `2 3` gives 2, `2 + 3)` 5 and `(1)(2)` 1, each with
   exit code 0, as `parse_expr` never checks that it reached the end. In the same change, let the
   parser consume its token list: `List.nth` for every token takes 14 s on a sum of 40,000 numbers.
1. Say when a number doesn't fit: `4611686018427387903 + 1` gives -4611686018427387904, and a
   number too long to read says only `Error: int_of_string`. And take a unary minus: `2 - 5`
   prints -3, but `-3 + 1` is an error.
1. Light: the README says how to build ocalc, not how to use or install it: expressions as
   arguments (`ocalc '2 + 3'`) or one line at a prompt, whole numbers only (`7 / 2` is 3), and
   `brew install lkurcak/tap/ocalc` or a release's binary.
1. Light: commit what dune writes: `ocalc.opam` has never had `dune-project`'s version, so
   `dune build` changes the checkout, and `dune fmt` changes `bin/main.ml` and the tests. Have CI
   run `dune build @fmt` and `git diff --exit-code` after the build.
1. Release 0.1.2: `dune-project`, `ocalc.opam` and a `v0.1.2` tag, then see that `brew install
   lkurcak/tap/ocalc` has it.

## Later

## Done

- A review of ocalc: six findings, five under Later and one for the owner under Now.
