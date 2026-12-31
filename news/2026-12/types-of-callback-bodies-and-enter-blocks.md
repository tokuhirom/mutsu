# Types of a `.map` block or a block with an `ENTER` stay inside it

```raku
my subset S of Int where 1;
say (1..3).map({ my $b = 1 ~~ S; my subset S of Int where 0; $b });
# (True True True), was (True False False)

my role R { method m { 'outer' } }
{ ENTER { 1 }; my role R { method m { 'inner' } } }
say (5 but R).m;   # outer, was inner
```
