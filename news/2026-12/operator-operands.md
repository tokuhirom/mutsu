# Operators read a Set, a Bag and an enum's value as their numbers

- `-set(1, 2)` was `0`, `bag(1, 1, 2) +| 4` was `4` and `set(1, 2) <=> 2` was
  `Less`: the numeric operators now use the total of a `Set`, `Bag` or `Mix`.
- `+^"ab"`, `"ab" %% 2` and `"ab" minmax 9` throw `X::Str::Numeric`, and
  `Buf.new(1) cmp 2` throws `X::Buf::AsStr`.
- `2 max 2e0` answers the right one of two equal values, as in Rakudo. A chain
  or a longer list still answers the first one.
- `A max 3` compiles when `A` is an enum's value, which used to be taken for a
  call of a routine `A`, and compares the value as a number.
- `Buf.new(1, 2).Hash` and `.hash` pair up the elements, and `{ a => 1 } ... 7`
  fails instead of counting from 1 (#24117).
