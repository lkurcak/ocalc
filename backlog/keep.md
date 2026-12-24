[← Backlog](../BACKLOG.md)

# Archive ocalc, or keep it?

ocalc is tagged "checking out ocaml", and it did that: 126 lines of OCaml, written on two days,
2025-10-30 and 2025-11-11. Since then only its CI, its releases and its version have changed. No
other repo of yours uses it, and your dotfiles don't install it. The two bottles of 0.1.1 in
homebrew-tap have been downloaded 10 times, and some of that may be CI.

tcalc, the calculator in T, already does more: variables, a unary minus, and errors that say where
they are. ocalc still gets some sums wrong without saying so (`2 3` gives 2).

What it costs to keep is mostly around it: a release workflow of 246 lines, twice the calculator,
which is its own because forge's shared one is for Rust; an entry with exceptions of its own in
forge-config's `forge.toml`; and a formula in homebrew-tap.

## Options

Choose one.

1. **Archive it.** The code and releases stay readable on GitHub. You archive the repo in its
   settings; an agent takes ocalc out of `forge.toml` and its formula out of homebrew-tap, so
   nobody installs a calculator that won't be fixed. `brew install lkurcak/tap/ocalc` stops
   working. What's under Later is dropped. It can be unarchived.
2. **Keep it, and finish it.** An agent does the items under Later and releases 0.1.2, and
   then you mark it done on almanac. The release workflow, the formula and forge's exceptions
   stay, to be kept up.
3. **Keep the code, stop shipping it.** An agent does the items under Later, and removes the
   release workflow, the formula and the release settings in `forge.toml`. The releases already
   out stay, and `dune exec ocalc` is how it's run.

## Pick

1: it was for trying OCaml, and that's done. 2 makes sense if you want to write more OCaml, and
then this is a good place to do it.
