# Binding a read-only variable anew from a sub or a block

- After `my $x := 3; sub g { $x := my $ = 5 }; g`, `$x` holds a container and
  can be assigned to. It stayed read-only outside the sub.
- The same holds for a block in a variable, the block of a `.map`, an `EVAL`
  and a method that binds a variable of its class body.
