use Test;

# ADR-11276 §9.220: a method object (`.^find_method`, `.^lookup`) answers
# `arity`/`count` and `candidates`/`dispatchees` from `Code`'s and `Routine`'s
# rows, not from a second copy in the instance fallback. Expectations are
# rakudo 2026.11's.

plan 10;

class C {
    multi method m(Int $a) { 1 }
    multi method m(Str $a, $b?) { 2 }
    method s($x, $y, *@z) { }
}

my $s = C.^find_method('s');
is $s.arity, 3, 'arity of a method object (the invocant counts)';
is $s.count, Inf, 'count of a method object with a slurpy';
my $name = 'arity';
is $s."$name"(), 3, 'arity through a dynamic name';
is C.^lookup('m').candidates.elems, 2, 'candidates';
is C.^lookup('m').dispatchees.elems, 2, 'dispatchees';
is-deeply C.^find_method('m').candidates.map(*.arity).List, (2, 2),
    "each candidate's arity";
$name = 'candidates';
is C.^lookup('m')."$name"().elems, 2, 'candidates through a dynamic name';

role R { method tag { 'r' } }
my $m = C.^lookup('m');
$_ does R for $m.candidates;
is $m.candidates[0].tag, 'r', 'a role mixed into a held candidate stays on it';

grammar G { token TOP { a } }
is G.^find_method('TOP').arity, 1, 'arity of a regex method object';

class D { submethod BUILD(:$x) { } }
is D.^find_method('BUILD').arity, 1, 'arity of a submethod object';
