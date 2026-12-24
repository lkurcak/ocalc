Each argument is an expression, and each gets a line:

  $ ocalc '2 + 3'
  5
  $ ocalc '2 + 3' '(2 + 3) * 4'
  5
  20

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
  Error: Expected number or (
  [1]
  $ ocalc '2 +'
  Error: Expected number or (
  [1]
  $ ocalc '* 2'
  Error: Expected number or (
  [1]
  $ ocalc '()'
  Error: Expected number or (
  [1]
  $ ocalc '(2 + 3'
  Error: Expected )
  [1]
  $ ocalc '(2 3)'
  Error: Expected )
  [1]
  $ ocalc '2 + x'
  Error: Unknown char: x
  [1]
