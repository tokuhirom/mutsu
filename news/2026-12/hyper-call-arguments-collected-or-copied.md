# Hyper method calls no longer hand a container to `+@a` and `is copy` parameters

When some method of the same name took a container, a hyper method call handed its
arguments on in their containers. A `+@a` parameter then bound the container itself
from the second call on, and an `is copy` parameter wrote into an element that did
not exist. Both now get what they ask for: a collected array, and a copy. A plain
value came to `+@a` uncollected in the same way.

```raku
class A { method m(\a) { 1 } }
class B { method m(+@a) { @a[0] = 9; @a } }
my $x = 1;
say (B.new xx 3)>>.m($x);   # ([9] [9] [9]), was ([9] 9 9)
say $x;                     # 1, was 9

class C { method m($a is copy) { $a = 9 } }
my @q = 1, 2;
(C.new,)>>.m(@q[3]);
say @q;                     # [1 2], was [1 2 (Any) 9]
```
