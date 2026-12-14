# Capture lists in grammar actions are cheaper

A grammar action that walks its captures, such as Cro::Uri's
`$result ~= ~$_ for @$0`, spent most of its time on bookkeeping rather than on
the captures.

- Several hot paths asked a lazy `Match` for its full view: reading `$0`, the
  `for` loop's element checks, and the aggregate probe. That view builds every
  attribute of the match object. They now ask the value's tag instead, so the
  match stays lazy.
- `.list` on a plain `List` or `Array`, or on a lazy `Match`, now gets its
  answer directly. Before, it went through the mutating method-call path's
  receiver probes. This covers `@$0` too. A grammar or class that declares its
  own `list`, an augment, a wrap, a typed or native array and an itemized
  value all still take the full dispatch.
- `for @$0` no longer tags `$0` as the loop's source binding. No binding has
  that name, so every loop entry used to walk the whole environment chain
  looking for it. Writes through the topic still reach the capture's
  elements.

An action of that shape (one or two elements) went from about 46,000 to about
22,000 instructions in callgrind, and reading `$0` alone went from about
10,400 to 5,900.
