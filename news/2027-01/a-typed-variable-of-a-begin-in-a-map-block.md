# A `.map` block that calls a method on a typed variable of a `BEGIN` no longer hangs

```raku
my Int $z = 200;
BEGIN { $z }
class A { method m { (1, 2).map({ $z.chars }).join } }
my $c = { $z.chars };
say $c();
say A.m;    # 33; the program stopped here for good
```

Two names were compared by following the containers of both at once. When one
container held the other, the second step waited for the lock the first one
had. One is followed after the other now.
