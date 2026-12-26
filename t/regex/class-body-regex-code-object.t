use v6;
use Test;

# A regex declared in a class (outside any module), taken as a code object:
# it belongs to the class, and reaches the lexical rules it was written beside
# (#24241).

plan 25;

class A {
    my regex c { . }
    my regex g { D<c> }
    my regex h { D<&c> }
    method package-of { &g.package.^name }
    method name-of { &g.name }
    method smart { "Dx" ~~ &g; $/ }
    method amp { ~("Dx" ~~ &h) }
    method alias { my &k = &g; ~("Dx" ~~ &k) }
    method literal { ~("Dx" ~~ /<g>/) }
    method match-method { ~"aDx".match(&g) }
    method interpolated { my $r = &g; ~("aDx" ~~ /a <{ $r }>/) }
    method split-by { "aDxb".split(&g).join('|') }
    method code { &g }
    method local { my regex l { D<c> }; "Dx" ~~ &l; ~$<c> }
    method local-package { my regex l { D }; &l.package.^name }
}

is A.package-of, 'A', '.package of a class body regex is the class';
is A.name-of, 'g', '.name is the bare name';
is A.smart, 'Dx', 'smartmatch against the code object matches';
is A.smart<c>, 'x', '... and the lexical rule it calls captures';
is A.amp, 'Dx', '<&c> in it reaches the lexical rule';
is A.alias, 'Dx', 'through an alias';
is A.literal, 'Dx', 'called from a regex literal';
is A.match-method, 'Dx', '.match with the code object';
is A.interpolated, 'aDx', '<{ $r }> of a lexical regex';
is A.split-by, 'a|b', '.split with the code object';
is A.local, 'x', 'a regex of a method calls the class body rule';
is A.local-package, 'A', '.package of a regex a method declares';

my $r = A.code;
is ~("Dx" ~~ $r), 'Dx', 'the code object still matches outside of the class';
is ~"aDx".match($r), 'Dx', '... with .match';
is ~("aDx" ~~ /a <$r>/), 'aDx', '... interpolated in a regex';

role R {
    my regex c { . }
    my regex g { D<c> }
    method m { ~("Dx" ~~ &g) ~ ' ' ~ &g.package.^name }
}
class K does R { }
is K.m, 'Dx R', 'a role body regex belongs to the role';

grammar G {
    my regex c { . }
    my regex g { D<c> }
    token TOP { <g> }
    method m { ~("Dx" ~~ &g) }
}
is G.m, 'Dx', 'in a grammar';
is ~G.parse('Dx'), 'Dx', '... whose rules still call it';

my regex outer { E }
class O { method m { &outer.package.^name } }
is O.m, 'GLOBAL', 'a mainline regex read in a method stays in GLOBAL';

my @seen;
class N {
    my regex g { D <?{ @seen.push(&?ROUTINE.name); 1 }> }
    method m { "D" ~~ &g }
}
N.m;
is @seen.unique.join(','), 'g', '&?ROUTINE.name in the regex is its bare name';

class W {
    my regex g { D }
    method m { my $n = 0; &g.wrap(-> | { $n++; callsame }); my $m = "D" ~~ /<g>/; "$m $n" }
}
is W.m, 'D 1', 'a wrapper of the class body regex runs when a literal calls it';

grammar Other { token TOP { <g> }; token g { D } }
class X1 {
    my regex g { D }
    method m { my $n = 0; &g.wrap(-> | { $n++; callsame }); Other.parse("D"); $n }
}
is X1.m, 0, "... but not when another grammar's own rule of that name runs";

class M {
    my regex g { D }
    method m { M.^add_method('h', &g); M.^can('h').elems }
    method l { my regex q { D }; M.^add_method('i', &q); M.^can('i').elems }
}
is M.m, 1, '^add_method takes a class body regex';
is M.l, 1, '^add_method takes a regex a method declares';

module Q { class B { my regex c { . }; my regex g { D<c> }; method m { ~("Dx" ~~ &g) ~ ' ' ~ &g.package.^name } } }
is Q::B.m, 'Dx Q::B', 'a class in a module, as before';
