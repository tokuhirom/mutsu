# An assignment keeps the role on a cloned `@`/`%`

`my @x; @x does R; my @y := @x.clone; @y = 1, 2` left `@y` a plain `Array`:
the list assignment refilled the container in place but replaced its node
contents with fresh ones that carried no composition, so the role `does` put
on the node was gone. The in-place refill now keeps the node's roles, as it
already kept its identity. A variable trait that mixes a role into a
nested-scope `@` declared with an initializer (`Trait::Traced`'s `my @foo is
traced = 1, 2, 3`) depends on this (#21619).
