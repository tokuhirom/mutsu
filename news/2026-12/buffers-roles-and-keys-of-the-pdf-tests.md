# Buffers, applied roles and hash subclasses behave as in Rakudo

These came out of the encryption tests of the `PDF` distribution.

- `+^`, `+|`, `+&`, `+<`, `+>`, `gcd`, `lcm`, `%%` and prefix `+^` read an
  operand that is a `Proxy` or an element of a `Buf`. They took it for 0:
  `Buf.new(1, 2).map(* +^ $n)` gave `$n` for every element.
- A native array assigned a `Buf` or a `Blob` takes its elements
  (`my uint8 @a = $buf`, an attribute, a slice), and a `Buf[T]` does
  `Positional[T]`.
- A role with arguments coerces with its own `COERCE`: `my B["h"]() $x = "a"`,
  `B["h"]("a")`. `my Buf() $b .= new: 1, 2` calls `Buf.new`, and a subset of
  the core, as in `UInt()`, is a coercion target of a variable.
- A class that `is Hash` reads an `Int`, an allomorph or a `Str` with a role
  mixed in as a string key (`$h{7}`), also through `callsame`. An `Int` with a
  role mixed in is an index.
- A `where` clause smartmatches an enum value taken out of an array, and reads
  an earlier named parameter that was declared as `:V($version)`.
- An `is rw` method that returns an attribute holding a value with a role is
  assignable.
- The types nested in a class or role that completes a stub are found.
- A class that does `Blob[uint8]` is narrower than `Blob` in a multi dispatch.
