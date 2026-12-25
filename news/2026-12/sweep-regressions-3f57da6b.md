# Ten distributions work again

A sweep found ten distributions that had stopped passing. Nine needed a fix
(#23922, #23923, #23925 to #23931):

- `my @a := $item` takes `push`, `append`, `pop` and the rest after a thread
  has started, and they land in the array of the item.
- An `ENTER` phaser, or a trait applied to a variable, may stand in a scope
  that declares the class, role, enum or subset of one of its variables.
- `my &infix:<o> = sub ...`, or an exported one, hides the core operator of the
  name.
- A block whose last statement is an assignment answers the container it
  assigned to, so `f() = 5` stores through it.
- `<{ ... }>` in a regex takes a quantifier and backtracks.
- The `;` that ends `:my $x := { 1; 2 };` in a regex is the one outside all
  blocks, quotes and comments of the initializer.
- A method of a role coerces its parameter to a `my class` of the role's body.
- `infix:<::>` is an operator that may have a precedence trait.
- A slang's action may declare a name again that it declared before.
- A parameter of a class's sub hides the class-body variable of its name also
  after that variable was written.
- `my package EXPORT::<tag> { our &f = ... }` may bind one name to different
  things in different tags; `use Module :tag` imports its own tag's.
- `$p<c>[0] = 9` stores into the array a Pair in `$p` holds also when a closure
  uses `$p`; the store was lost.
- `my @a is default(1) will enter { .push(42) }` keeps what the phaser pushed.
- `slip($s, 4)` and other list routines take the elements of a Slip in `$s`
  also in a routine or block that hands out a container.
