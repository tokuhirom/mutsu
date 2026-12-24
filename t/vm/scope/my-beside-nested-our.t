use v6;
use Test;

# A `my` variable and another scope's variable of the same name (#23622): an
# `our` one or a `my` one a nested scope of a module or class body declares.

plan 34;

my @seen;

# --- `my` beside a nested `our` ---

module M1 { my $q = 3; { our $q = 5 }; our sub g { $q } }
is M1::g(), 3, 'a sub of a module reads the `my`, not the block\'s `our`';
is $M1::q, 5, 'the package variable has the value the block gave it';

class C1 { my $q = 3; { our $q = 5 }; method m { $q } }
is C1.m, 3, 'a method reads the `my` of the class body';

class C2 { my $q = 3; { our $q = 5 }; @seen.push: $q }
is @seen.pop, 3, 'a later statement of the class body reads the `my`';

class C3 { my $q = 3; if 1 { our $q = 5 }; @seen.push: $q }
is @seen.pop, 3, '... after an `if` too';

class C4 { my $q = 3; { our $r = 5 }; method m { $q } }
is C4.m, 3, 'an `our` of another name changes nothing';

# --- `my` beside a nested `my`, in a class body ---

class C5 { my $q = 3; { my $q = 5; @seen.push: $q }; @seen.push: $q; method m { $q } }
is-deeply @seen.splice, [5, 3], 'a block\'s `my` ends with the block';
is C5.m, 3, '... and a method reads the body\'s';

class C6 { my @q = 3; { my @q = 5; @seen.push: @q.join }; @seen.push: @q.join }
is-deeply @seen.splice, ['5', '3'], 'the same for an array';

class C7 { my %q = a => 1; { my %q = b => 2; @seen.push: %q.keys.join }; @seen.push: %q.keys.join }
is-deeply @seen.splice, ['b', 'a'], 'the same for a hash';

class C8 { my $q = 3; if 1 { my $q = 5; @seen.push: $q } else { my $q = 6 }; @seen.push: $q }
is-deeply @seen.splice, [5, 3], 'the same for a branch';

class C9 { my $q = 3; for 1 -> $q { @seen.push: $q }; @seen.push: $q }
is-deeply @seen.splice, [1, 3], 'the same for a loop parameter';

class C10 { my $q = 3; { { my $q = 5; @seen.push: $q }; @seen.push: $q; $q = 4 }; @seen.push: $q; method m { $q } }
is-deeply @seen.splice, [5, 3, 4], 'a write between the scopes is to the body\'s';
is C10.m, 4, '... which the method reads';

role R1 { my $q = 3; { my $q = 5 }; method m { $q } }
class C11 does R1 { }
is C11.m, 3, 'the same in a role body';

grammar G1 { my $q = 3; { my $q = 5; @seen.push: $q }; @seen.push: $q }
is-deeply @seen.splice, [5, 3], 'the same in a grammar body';

class C12 { our $q = 3; { my $q = 5; @seen.push: $q }; @seen.push: $q }
is-deeply @seen.splice, [5, 3], 'a block\'s `my` beside the body\'s `our`';
is $C12::q, 3, '... leaves the package variable alone';

my $outer = 3;
class C13 { { my $outer = 5; $outer++ }; $outer = 7 }
is $outer, 7, 'a write after the block reaches the enclosing `my`';

# --- the body's routines, called from the shadowing scope ---

class C14 { my $q = 3; sub f { $q }; { my $q = 5; @seen.push: f() } }
is @seen.pop, 3, 'a sub called from the block reads the body\'s variable';

class C15 { my $q = 3; sub f { $q++ }; { my $q = 5; f(); @seen.push: $q }; @seen.push: $q; method m { $q } }
is-deeply @seen.splice, [5, 4], 'a sub writes the body\'s variable';
is C15.m, 4, '... and the method sees the write';

class C16 { my $q = 3; method f { $q }; { my $q = 5; @seen.push: C16.f } }
is @seen.pop, 3, 'the same for a method';

class C17 { my @q = 3; sub f { @q.join }; { my @q = 5; @seen.push: f() } }
is @seen.pop, '3', 'the same for an array';

class C18 { my $q = 3; sub f { $q }; if 1 { my $q = 5; @seen.push: f() } }
is @seen.pop, 3, 'the same for a branch';

class C19 { my $q = 3; my $c = { $q }; { my $q = 5; @seen.push: $c() } }
is @seen.pop, 3, 'the same for a closure';

# --- a `my` and an `our` one after the other ---

{ my $late = 3; { my $late = 5 }; is $late, 3, 'a `my` whose name the unit later declares with `our`' }
our $late = 5;
is $late, 5, '... and the `our`';

# --- an `our` of one name in each of two packages ---

module P1 { our $q = 1; { $q++ }; is $q, 2, 'the first package reads its own variable after a block' }
module P2 { our $q = 7; { $q++ }; is $q, 8, '... and the second its own' }
is $P1::q, 2, '... which the qualified name agrees with';
is $P2::q, 8, '... for both';
module P3 { our @q = 1; { @q.push: 2 }; is @q.elems, 2, '... an array too' }
module P4 { our @q = 7; { @q.push: 1 }; is @q[0], 7, '... in either package' }

