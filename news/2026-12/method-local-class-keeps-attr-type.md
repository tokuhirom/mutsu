# A method's `my class` no longer retypes its class's attributes

```raku
class Item { }
class Holder {
    has Item %.items;
    method store() { my $d = Item; { my class Item { }; %!items = (a => $d.new) }; self }
}
```

`Holder.new.store` died with `expected Holder::Item but got Item`: once the
method had declared its own `my class Item`, every check of `Holder`'s
`has Item` attributes resolved the spelling to that method-local class, even
from other methods and after the method returned. A `my` type a method of
the class declares is now kept out of the attribute's type resolution, as in
rakudo (#22996).
