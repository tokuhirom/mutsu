use Test;

# A core `is` trait gives the routine a method, and a routine without the trait
# has no such method (#23411).

plan 25;

sub pure is pure { 1 }
sub plain { 1 }
is-deeply &pure.is-pure, True, '`is pure` answers `.is-pure`';
dies-ok { &plain.is-pure }, '... and a routine without it has no such method';
is &plain.^can('is-pure').elems, 0, '... nor does `.^can` list one';
sub also-pure { also is pure; 1 }
ok &also-pure.is-pure, '`also is pure`';
my &f = sub () is pure { 3 };
is f(), 3, 'an anonymous sub with the trait runs';
ok &f.is-pure, '... and answers it';
ok &pure.clone.is-pure, 'so does a clone';
sub capture(|c) is pure { }
is-deeply &capture.assuming(1).?is-pure, Nil, '`.assuming` answers a new routine';

sub old is DEPRECATED { }
sub older is DEPRECATED('the new one') { }
is &old.DEPRECATED, 'something else', '`is DEPRECATED`';
is &older.DEPRECATED, 'the new one', '... with a message';
sub hidden is hidden-from-backtrace { }
ok &hidden.is-hidden-from-backtrace, '`is hidden-from-backtrace`';
sub node is pure is nodal { }
ok &node.nodal && &node.is-pure, 'two traits';

class C {
    method p is pure { }
    method n is nodal { }
    method d is DEPRECATED('q') { }
    method none { }
    multi method m(Int) is pure { }
    multi method m(Str) { }
}
ok C.^lookup('p').is-pure, 'a method';
ok C.^lookup('n').nodal, '`is nodal` on a method';
is C.^lookup('d').DEPRECATED, 'q', '`is DEPRECATED` on a method';
is-deeply C.^lookup('none').?nodal, Nil, 'a method without a trait';
is-deeply C.^lookup('m').candidates.map({ .?is-pure }).List, (True, Nil), 'each multi candidate for itself';
role R { method r is pure { } }
class D does R { }
ok D.^lookup('r').is-pure, 'a method composed from a role';

proto fam(|) is pure { * }
multi fam(Int) { }
ok &fam.is-pure, 'the dispatcher answers for its `proto`';
is-deeply &fam.candidates[0].?is-pure, Nil, '... and not for the candidates';

ok &sin.is-pure && &infix:<+>.is-pure, 'core routines that are pure';
is-deeply &say.?is-pure, Nil, '... and one that is not';
ok List.^lookup('elems').nodal, 'a core method that is nodal';
is-deeply Str.^lookup('chars').?nodal, Nil, '... and one that is not';
is Q[sub f is pure { 5 }; f() if &f.is-pure].AST.EVAL, 5, 'through the RakuAST';
