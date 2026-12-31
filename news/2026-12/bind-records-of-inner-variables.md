# A bound inner variable no longer redirects stores to an enclosing one of its name

```raku
my $y = 20;
sub run($n) { my $x = 1; if $n { my $x; $x := $y }; $x++; $x }
run(1);
say $y;    # 20; was 2
```

The bind of the inner `$x` recorded `$y` under the name `x`, and the record
outlived the block, so the store into the enclosing `$x` changed `$y`. The
declaration now starts without a record, and the exit of its scope puts back
what was there (branches, loops, `once`).

Two more fixes:

- `:my Bool $*NAME = …` in a rule: the tokens it calls see a dynamic variable
  whose declaration has a type (Net::Telnet).
- `Attribute.set_value($obj, @a[0])` binds the container of the element, as it
  did for a plain variable; so does an element that does not exist yet, a
  sigilless name, `my $z = 3` and an `is rw` accessor. `Pair.new('k', c)` of a
  sigilless `c` keeps its container too.
