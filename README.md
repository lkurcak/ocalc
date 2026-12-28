# ocalc

A simple calculator, written in OCaml.

```sh
$ ocalc '2 + 3 * 4'
14
$ ocalc '-(2 + 3)' '7 / 2'
-5
3
$ ocalc
Enter expression: (10 - 6) / 2
2
```

Each argument is an expression, and gets a line with its value. With no arguments, ocalc asks
for one expression. Quote them, or the shell takes the `*` and the parentheses for itself.

It has `+ - * /`, a minus in front of a number or a parenthesis, and parentheses, in whole
numbers only: `/` drops the remainder, so `7 / 2` is 3 and `-7 / 2` is -3. Numbers go from
-4611686018427387904 to 4611686018427387903, and an answer that doesn't fit is an error.

An error goes to stderr, says what's wrong, and ends ocalc with exit code 1:

```sh
$ ocalc '2 3'
Error: Expected an operator, found 3
```

## Installing

```sh
brew install lkurcak/tap/ocalc
```

Or take the binary from [the latest release](https://github.com/lkurcak/ocalc/releases/latest):
there's one for macOS on Apple silicon, Linux on x86-64 and arm64, and Windows on x86-64.
The Linux ones need glibc 2.38 or later, which Debian 13 and Ubuntu 24.04 have, and Debian 12
and Ubuntu 22.04 don't: there, build ocalc from source, as below.

## Building (for development purposes)

Build:
```sh
dune build
```

Build and watch:
```sh
dune build -w
```

## Running

Run:
```sh
dune exec ocalc
```

Run and watch:
```sh
dune exec ocalc -w
```

## Testing

Run only tests whose dependencies have changed:
```sh
dune test
```

Run all tests:
```sh
dune test -f
```

`test/test_ocalc.ml` checks what expressions come to, and `test/cli.t` what ocalc prints and
exits with. After a change meant to alter what it prints, `dune promote` rewrites `cli.t`.

## Formatting

```sh
dune fmt
```

It needs the version of ocamlformat that `.ocamlformat` names. CI checks the formatting, and
that `ocalc.opam`, which `dune build` writes from `dune-project`, is committed.
