[← Backlog](../BACKLOG.md)

# Release the last fixes as 0.1.3?

ocalc's Decisions say it's released as 0.1.2. Since then, on `main`:

- An answer that can't be written is an error. In 0.1.2, `ocalc 1 > /dev/full` prints nothing and
  exits 0.
- An error comes after the answers before it: `ocalc '1 + 1' '1 / 0'` prints the 2 first.
- `ocalc '2 × 3'` names the `×`, not one byte of it.
- `ocalc < /`, which can't be read, ends with an error and exit code 1. In 0.1.2 it's an uncaught
  exception, with exit code 2.

No sum comes out different. `brew install lkurcak/tap/ocalc` and the binaries on GitHub stay as they
are until there's a release.

## Options

Choose one.

1. **Release 0.1.3.** A session merges #9 first, Dependabot's bump of the release workflow's actions,
   and tries it with a run that publishes nothing. Then it tags 0.1.3 and sees the formula in
   homebrew-tap through. It costs nothing but the session.
2. **Leave it at 0.1.2.** The fixes are there for whoever builds ocalc from source, and #9 is merged
   or closed on its own.

## Pick

1: losing an answer without a word is the one real fault left in 0.1.2, and 0.1.2 is what whoever
installs ocalc gets.
