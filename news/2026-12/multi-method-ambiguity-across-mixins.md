# Ambiguous multi method calls: the right message, and roles mixed in one after the other

`Ambiguous call to 'm(...)'` for methods now names the types of the arguments and lists only the
candidates that tie, each on the class or mixin that declares it and with its file and line, as
rakudo does.

Two calls also pick differently:

- `(5 but A) but B` makes a subclass per mixin. A `multi` of `A` that is narrower in an argument now
  ties with one of `B`, or wins through a `where` or a literal; the newest role used to win
  whenever it took the arguments. A `multi` of `B` hides a method of `A` that is not a `multi`.
- An invocant written without a type (`method m($x: Int $a)`) is a `Mu`, so a candidate with a typed
  or an unwritten invocant is narrower.
