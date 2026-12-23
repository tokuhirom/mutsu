# Hyper operators, reversed assignments and operands without a number

- A hyper operator between a list and a hash (`(1, 2) »+» %(a => 1)`) is refused
  as in Rakudo, instead of pairing the elements in an arbitrary order. A Pair is
  worked on by its value: `(a => 1) »+« (a => 2)` is `a => 3` (#23320).
- `RR-=`, `ZR-=`, `Z»R-=«`, `»R-=«` and the bracketed word operators
  `X[and]=`, `Z[or]=` parse and assign to the operand Rakudo assigns to (#23320).
- `(@a | @b) X+= 1` and `(@a & @b) »+=» 1` write to the containers inside the
  Junction (#23320).
- An operator or numeric routine that is given a Pair or a block
  (`(a => 1) + 1`, `sqrt({;})`) dies instead of working with `0` or `NaN`, and one
  given a path numifies its string: `"a".IO + 1` fails, `"3".IO + 1` is `4`
  (#23320).
- `sqrt`, `floor`, `round` and the other numeric routines count the elements of a
  list or hash argument, as the methods do (#23320).
