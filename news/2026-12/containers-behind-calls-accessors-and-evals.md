# Stores through an accessor, an object hash and `undefine` reach the container

- `$obj.a[0] := $var` binds the element of the attribute to `$var` (#23886). It
  used to bind a copy.
- An element bound to a bare value (`@a[0] := 5`) now refuses a store through an
  accessor or a routine too: `$obj.a[0] = 6`, `f()[0] = 6`, `f()<k> = 6`.
- `my %h{Int}; %h{1}{2}{3} = 5` files the key `1` as an `Int`, and refuses a key
  the hash does not take (#24002).
- `$a =:= $b` is False for two variables that both hold a type object.
- `undefine lent()`, `undefine $obj.x` and `undefine @a.head` clear the container
  they are given.
- `@a.first(*, :end) = 9`, `:k` and `:p` refuse the store.

# A plain array takes the elements of a shaped one, not its shape

`our @a = @shaped`, `state @a = @shaped`, `@!x = @shaped`, `submethod BUILD(:@!x)`
and `has @.x = Array.new(:shape(2), 1, 2)` now make an array that can grow, as
`my @a = @shaped` did (#24001).
