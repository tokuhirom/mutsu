# `.raku` names the node a structure loops back to

A structure that holds itself, inside another one, declared a name for the
outermost array instead of the one that loops:

```raku
my @a = 1; @a.push(@a);
my @b = 2, @a;
say @b.raku;
# was ((my @Array_1) = [2, [1, @Array_2]])
# now [2, ((my @Array_2) = [1, @Array_2])]
```

- The same goes for hashes.
- A `List` that holds itself is named as one: `(my \List_1 = $(1, List_1))`.
- In a `$` container the item is what the name is declared with:
  `((my %Hash_1) = ${:a(%Hash_1)})`.
