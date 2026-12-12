# A BEGIN-time closure captures its scope's static pad container

A closure that a nested `BEGIN` makes over a variable of its own block,
routine or loop now holds that scope's static container, as on rakudo
(ADR-20690 option A, #20690):

```raku
{ my $w = 2; BEGIN my &g = { ($w // "u") ~ $_ }; say g(3) }   # u3 (was 23)
for 1..3 { my $w; BEGIN my $c = { $w = ($w // 0) + 10; $w };
           say $w // 'u'; $c() }                              # u 10 20 (was u u u)
```

The parse-time run binds a scope variable to a container that it keeps,
not to a copy. The replay where the `BEGIN` stood binds that container as
the variable's static cell, and the prologue lift now binds a scalar to its
cell too. Each entry of the scope still starts from a fresh container that
holds the cell's current value. The run-time assignments of the scope do not
reach the closure, and what the closure writes seeds the next entry.

The parse-time loader no longer declines such a `BEGIN` ("a closure keeps a
parse-time copy of a block variable", "a stash entry may keep a parse-time
copy of a block variable"). These `BEGIN`s now run at parse time, and they
no longer hold later `BEGIN`s of the unit in the prologue. A declaring
`BEGIN my $c = ($w = 5)` now leaves what it wrote in `$w` as the static
value too.
