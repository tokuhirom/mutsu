# A wrapped core method runs for every form of the call

A `.wrap` on a core method or operator was skipped by several forms of the call
(#23411). The wrapper now runs, as in Rakudo, for:

- `@a.push($x)` and `push @a, $x`, in a hot loop too;
- hyper calls (`@words>>.lc`) and `.+lc` / `.*lc`;
- the routine of the same name: `uc($s)`, `keys %h`, `split(",", $s)`,
  `.map(&uc)` and so on;
- `+@a`, which is `@a.elems`;
- `-$x` and `-«@a`, for a wrapped `prefix:<->`.

Programs that wrap no core method take the same paths as before.
