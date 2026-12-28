use Test;

# `.cando` asks about named arguments only where the signature declares some,
# and `.assuming` keeps a `*` as a value where a slurpy or a capture takes it.

plan 25;

is-deeply (sub f1(*@a) { }).cando(\(:k(3))).elems, 1, 'a slurpy routine and an unknown named argument';
is-deeply (sub f2() { }).cando(\(:x(1))).elems, 1, 'a routine without parameters';
is-deeply (sub f3($a) { }).cando(\(1, :x)).elems, 1, 'a routine with one positional parameter';
is-deeply (sub f4($a) { }).cando(\(:x)).elems, 0, 'a missing positional still counts';
is-deeply (sub f5(Str $a) { }).cando(\(1, :x)).elems, 0, 'and so does the type';
is-deeply (sub f6($a, :$y) { }).cando(\(1, :x)).elems, 0, 'a declared named parameter makes others unexpected';
is-deeply (sub f7($a, :$y) { }).cando(\(1, :y)).elems, 1, 'the declared one is taken';
is-deeply (sub f8($a where 1) { }).cando(\(1, :x)).elems, 0, 'a where clause asks about them too';
subset Pos of Int where * > 0;
is-deeply (sub f9(Pos $a) { }).cando(\(1, :x)).elems, 0, 'and so does a subset';
is-deeply (sub f10(Pos $a) { }).cando(\(1)).elems, 1, 'which takes the bare call';
is-deeply (-> $a { }).cando(\(1, :x)).elems, 0, 'a block binds the arguments';
multi g(Int $a) { }
multi g(Str $a) { }
is-deeply &g.cando(\(1, :x)).elems, 1, 'the candidates of a multi';

is-deeply (sub (*@a) { @a }).assuming(*, 2)(1).raku, [*, 2, 1].raku, 'a slurpy keeps the *';
is-deeply (sub (**@a) { @a }).assuming(*, 2)(1).raku, [*, 2, 1].raku, 'so does **@a';
is-deeply (sub (+@a) { @a }).assuming(*, 2)(1).elems, 3, 'and +@a';
is-deeply (sub (|c) { c.list }).assuming(*, 2)(1).raku, (*, 2, 1).raku, 'a capture keeps it';
is-deeply (sub ($x, *@a) { $x, @a.elems }).assuming(*, 2)(1, 3), (1, 2), 'a * for a plain parameter is left to the call';
is-deeply (sub ($x, *@a) { $x, @a.raku }).assuming(*, *, 2)(1, 3), (1, [*, 2, 3].raku), 'the next one goes to the slurpy';
is-deeply (sub (*@a) { @a.elems }).assuming(*, 2).assuming(5)(6), 4, 'a second .assuming fills no * of a slurpy';
is-deeply (sub ($a, $b) { $a, $b }).assuming(*, 2).assuming(5)(), (5, 2), 'but the one of a parameter';
is-deeply (sub ($a, $b) { $a, $b }).assuming(Inf)(1), (Inf, 1), 'Inf is a value';

multi h(Int $a, :$x) { $a, $x }
multi h(Str $a, $b) { $a, $b }
is-deeply &h.assuming(:x(1))(3), (3, 1), 'a multi takes an assumed named argument';
is &h.assuming(:y(1)).arity, 0, 'also one that no candidate has';
throws-like { &h.assuming(:y(1))(3) }, X::Multi::NoMatch, 'the call refuses it';
throws-like { (sub ($a) { }).assuming(:x(1)) }, Exception, message => /Unexpected/, 'an only sub refuses it at once';
