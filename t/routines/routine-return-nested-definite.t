use Test;

# A routine with a definite return value (`--> 42`) answers it for its own
# bare `return` and for falling off its end. A `return` nested in an inner
# block is the `return` sub, which returns its argument -- `Nil` included
# (#20539).

plan 21;

sub nested-if($x --> 42) { if $x { return } }
is-deeply nested-if(1), Nil, 'bare return in an if block is Nil';

sub nested-if-nil($x --> 42) { if $x { return Nil } }
is-deeply nested-if-nil(1), Nil, 'return Nil in an if block is Nil';

sub top(--> 42) { return }
is top(), 42, 'top-level bare return is the definite value';

sub top-then($x --> 42) { return; flunk "unreached" }
is top-then(1), 42, 'top-level bare return before more statements';

sub modifier-if($x --> 42) { return if $x; flunk "unreached" }
is modifier-if(1), 42, 'return with an if modifier stays top-level';

sub modifier-unless(--> 42) { return unless 0 }
is modifier-unless(), 42, 'return with an unless modifier stays top-level';

sub modifier-for(--> 42) { return for 1 }
is modifier-for(), 42, 'return with a for modifier stays top-level';

sub modifier-given(--> 42) { return given 1 }
is modifier-given(), 42, 'return with a given modifier stays top-level';

sub ternary($x --> 42) { $x ?? (return) !! flunk "unreached" }
is ternary(1), 42, 'return in a ternary stays top-level';

sub in-for($x --> 42) { for 1 { return } }
is-deeply in-for(1), Nil, 'bare return in a for block is Nil';

sub in-bare(--> 42) { { return } }
is-deeply in-bare(), Nil, 'bare return in a bare block is Nil';

sub in-do(--> 42) { do { return } }
is-deeply in-do(), Nil, 'bare return in a do block is Nil';

sub in-try(--> 42) { try { return } }
is-deeply in-try(), Nil, 'bare return in a try block is Nil';

sub in-while(--> 42) { while 1 { return } }
is-deeply in-while(), Nil, 'bare return in a while block is Nil';

sub nested-value($x --> 42) { if $x { return 7 } }
is nested-value(1), 7, 'a nested return keeps its own value';

sub falls-off($x --> 42) { if $x { $x.Str } }
is falls-off(1), 42, 'falling off the end is the definite value';

sub in-decl(--> 42) { my $a = (return) }
is in-decl(), 42, 'return in a declaration initializer stays top-level';

class C {
    method m(--> 42) { if 1 { return } }
    method t(--> 42) { return }
    method v(--> 42) { if 1 { return 7 } }
    method f(--> 42) { for 1 { return } }
}
is-deeply C.m, Nil, 'bare return nested in a method block is Nil';
is C.t, 42, 'top-level bare return of a method is the definite value';
is C.v, 7, 'a nested return in a method keeps its own value';
is-deeply C.f, Nil, 'bare return in a method for block is Nil';
