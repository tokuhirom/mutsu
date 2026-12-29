# Containers handed on by `take-rw`, lists, named arguments and Proxies

- `take-rw $o.x`, `take-rw $!x`, `take-rw ($v)`, `take-rw (1 ?? $v !! 3)` and `take-rw %h<new>`
  hand out the container, so a loop over the `gather` writes it.
- `+a` of a sub declared in a block and `**@a is raw` write the caller's variables.
- `(%h<new>, 1).map({ $_ = 9 })`, `(%h<new>,)[0] = 9` and `f(x => %h<new>)` with `:$x is raw`
  create the element.
- `$o.x foo 9` passes the attribute's container to an operator whose parameter is `is rw`.
- `my $g := $proxy; $g++`, `say ($g = 4)`, `$_ += 1`, `$o.y++` and `$o.y = 4` of an attribute bound
  to a Proxy run its `STORE`. They replaced the Proxy before.
- `submethod BUILD(:$y is raw)` receives a Proxy as it is, and a multi with `is rw` parameters is
  chosen by the value a Proxy FETCHes.
- `@a[$i - 1][0] // 5` in a `:=`, an `is rw` argument or `take-rw` keeps the container of the element.
