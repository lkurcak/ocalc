Each argument is an expression, and each gets a line:

  $ ocalc '2 + 3'
  5
  $ ocalc '2 + 3' '(2 + 3) * 4'
  5
  20

One that starts with a minus isn't an option:

  $ ocalc '-3 + 1'
  -2

With none, it asks for one:

  $ echo '2 + 3' | ocalc
  Enter expression: 5
  $ ocalc < /dev/null
  Enter expression: 

An error goes to stderr, and exits with 1:

  $ ocalc '1 / 0'
  Error: Division by zero
  [1]
  $ ocalc '1 / 0' 2> /dev/null
  [1]
  $ echo '1 / 0' | ocalc
  Enter expression: Error: Division by zero
  [1]

What's before it is still worked out, and what's after it isn't:

  $ ocalc '1 + 1' '1 / 0' '2 + 2' 2> /dev/null
  2
  [1]

What can be wrong with an expression:

  $ ocalc ''
  Error: Expected a number, found the end
  [1]
  $ ocalc '2 +'
  Error: Expected a number, found the end
  [1]
  $ ocalc '* 2'
  Error: Expected a number, found *
  [1]
  $ ocalc '2 * + 3'
  Error: Expected a number, found +
  [1]
  $ ocalc '2 + / 3'
  Error: Expected a number, found /
  [1]
  $ ocalc '()'
  Error: Expected a number, found )
  [1]
  $ ocalc '(2 + 3'
  Error: Expected an operator or ), found the end
  [1]
  $ ocalc '(2 3)'
  Error: Expected an operator or ), found 3
  [1]
  $ ocalc '2 + x'
  Error: Unknown char: x
  [1]
  $ ocalc '2 3'
  Error: Expected an operator, found 3
  [1]
  $ ocalc '2 + 3)'
  Error: Expected an operator, found )
  [1]
  $ ocalc '(1)(2)'
  Error: Expected an operator, found (
  [1]
  $ ocalc '-'
  Error: Expected a number, found the end
  [1]

What doesn't fit in a number:

  $ ocalc '4611686018427387904'
  Error: 4611686018427387904 doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
  $ ocalc '-4611686018427387905'
  Error: -4611686018427387905 doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
  $ ocalc '4611686018427387903 + 1'
  Error: 4611686018427387903 + 1 doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
  $ ocalc '-4611686018427387904 + -1'
  Error: -4611686018427387904 + -1 doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
  $ ocalc '-4611686018427387904 - 1'
  Error: -4611686018427387904 - 1 doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
  $ ocalc '0 - -4611686018427387904'
  Error: 0 - -4611686018427387904 doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
  $ ocalc '4611686018427387903 * 2'
  Error: 4611686018427387903 * 2 doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
  $ ocalc '-1 * -4611686018427387904'
  Error: -1 * -4611686018427387904 doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
  $ ocalc '-4611686018427387904 * -1'
  Error: -4611686018427387904 * -1 doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
  $ ocalc '-4611686018427387904 / -1'
  Error: -4611686018427387904 / -1 doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
  $ ocalc '-(-4611686018427387904)'
  Error: -(-4611686018427387904) doesn't fit between -4611686018427387904 and 4611686018427387903
  [1]
