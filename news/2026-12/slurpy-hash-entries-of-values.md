# An entry of a slurpy hash that is a value refuses writes

A routine with `*%h` could write to every entry of `%h`, also to one that the
call passed as a value (#25904). Such an entry is in no container, and a write
to it now dies as in Rakudo:

```raku
sub f(*%h) { %h<k> = 9; %h }
my \t = 4;
f(k => t);           # dies; it answered {k => 9}
my $x = 4;
f(k => $x);          # still writes $x
```

The same holds for a literal, an item of a `List`, a read-only parameter that
a block hands on, and the implicit `%_` of a method. An item of a `List` that
an accessor answers (`$o.l[0] = 9`) refuses the write too, and an entry of
`%*ENV` can be bound: `my $r := %*ENV<X>`.
