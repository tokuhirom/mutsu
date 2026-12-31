# A sub in a role's body keeps its hold on the role body's `my` variables

```raku
role Counter { my $c = 0; sub add($n) { $c += $n; $c }; method add { add(1) } }
class A does Counter { }
A.add for ^300;
say A.add;      # 301; was (Any)
```

A role body has a scope of its own in each class that does it. A `sub` of the
body, called with an argument, did not enter that scope: it found `$c` only
because the calling method's frame happened to hold it. Three things went wrong
without an error:

- once the method had run about 200 times and was compiled for its types, the
  sub answered `(Any)`;
- a calling method with a `my $c` of its own handed the sub that variable, from
  the first call on, when the method's variables were visible by name (an `EVAL`
  in it);
- a sub that does nothing but answer the variable, `sub get($n) { $c }`, answered
  `Nil` to a calling method with a `my $c` of its own.

mutsu 2.1.0 has all three; 2.0.0 has none.
