# A store into a bound attribute goes by the container it is bound to

`$!x := $v` makes the attribute hold the container of `$v`. A later store
through the attribute went by the declaration of the attribute, unless the
container had a type under another name:

```raku
class C { has Int $.x is rw is default(9); method b(\v) { $!x := v; self } }
my $v = 1;
my $o = C.new.b($v);
$o.x = "s";      # died; now $v is "s", as in Rakudo
$o.x = Nil;      # gave 9; now $v is Any
```

Now the container's own type, `where` clause and default decide, for `$o.x = …`,
for `$!x = …` in a method or a closure, for list assignments, the topic and `is
rw` parameters. A qualified accessor (`$o.Parent::x = 6`) stores into the
container too, where it used to replace it.

The container also keeps the `:D` or `:U` of the declaration: `$r = Nil` through
`my $r := $o.x`, with `has Int:D $.x is rw`, is refused.
