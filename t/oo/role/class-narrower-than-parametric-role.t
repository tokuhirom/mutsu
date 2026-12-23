use Test;

# A class that does `P["a"]` is narrower than the bare role `P` (#23380).
plan 6;

role P[Str $x] { }
class N does P["a"] { }
class M is N { }
multi r(P $x) { "p" }
multi r(N $x) { "n" }
is r(N.new), "n", 'an instance';
is r(N), "n", 'a type object';
is r(M.new), "n", 'a subclass';

role Q does P["b"] { }
class O does Q { }
multi s(P $x) { "p" }
multi s(Q $x) { "q" }
is s(O.new), "q", 'a role that does the parametric role is narrower';

role G[::T] { }
class H does G[Int] { }
multi t(H $x) { "h" }
multi t(G $x) { "g" }
is t(H.new), "h", 'a type argument';
multi u(Any $x) { "any" }
multi u(P $x) { "p" }
is u(N.new), "p", 'the bare role is narrower than Any';
