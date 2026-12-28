# Smartmatches between values of different kinds

An object that is no number was accepted by every range: `C.new ~~ 0..1`, also
in `when`, `.grep` and `where`. It is placed by `cmp` now. These follow rakudo
too:

- A number matches the number the topic stands for, whatever the kind of
  number: `slip(1, 2) ~~ 2`, `\(1, 2) ~~ 2`, `(a => 0.5).Mix ~~ 5e-1`,
  `(1, 2) ~~ FatRat.new(2, 1)`, `True ~~ 1+0i`. So does a `Duration`.
- `(1, 2) ~~ \(1, 2)` and `"a" ~~ "a".NFC` are false.
- `('a', 'b').Seq ~~ %h` and `('a'..'c') ~~ %h` look each element up, and
  `Buf.new(1, 2) ~~ set(1, 2)` compares the elements.
- `Nil ~~ :!x` answers instead of throwing, and `NaN ~~ :isNaN` asks the method.

Also:

- `cmp`, and `.sort` with it, compares an object that has a `Numeric` method but
  is no `Real` by its string, not by that number. A range of numbers asks a
  `Cool` object for its number.
- `.toggle` asks its conditions as its elements are read, not at the call.
- `push`, `append`, `unshift` and `prepend` on `Mu`, on a class outside `Any`
  and on a role throw instead of making an Array.
- `$/.collate` sorts the captures of the match (#25141).
