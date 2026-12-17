use Test;

# A multi method whose candidates differ only by `where` clauses resolves
# repeated calls of one argument type through a recorded plan of `where`
# checks (#22467). Each call must still run exactly the `where` clauses a
# fresh resolution runs, in the same order, and pick by the values of THIS
# call -- including a value that takes a path no earlier call took.

plan 9;

my @log;
class K {
    multi method m(Int $x where { @log.push("pos"); $x > 0 }) { "pos" }
    multi method m(Int $x where { @log.push("zero"); $x == 0 }) { "zero" }
    multi method m(Int $x) { "neg" }
    multi method m(Str $x) { "str" }
}
my $k = K.new;

is-deeply (1, 2, 0, -1, 5, 0, -3).map({ $k.m($_) }).List,
    <pos pos zero neg pos zero neg>,
    'each call is decided by its own value';
is-deeply @log.List,
    <pos pos pos zero pos zero pos pos zero pos zero>,
    'the where clauses run in rank order, once each, and only as far as needed';

@log = ();
is $k.m("a"), "str", 'another argument type has its own plan';
is-deeply @log.List, (), 'a candidate of another type runs no where clause';

# A where clause that dies: the error reaches the caller on every call, and
# a later call of the same type still dispatches.
class D {
    multi method m(Int $x where { die "boom" if $x == 13; $x > 10 }) { "big" }
    multi method m(Int $x) { "small" }
}
throws-like { D.m(13) }, Exception, message => "boom", 'a where clause that dies propagates';
throws-like { D.m(13) }, Exception, message => "boom", 'and does so again';
is (D.m(11), D.m(3)).join(","), "big,small", 'later calls still dispatch';

# An ambiguous call stays ambiguous every time.
class A {
    multi method m(Int $x where * > 0) { 1 }
    multi method m(Int $x where * > 0) { 2 }
}
is A.m(5), 1, 'two where candidates that both bind: the first declared wins';

# A where clause that calls the same multi (nested dispatch while a plan is
# being recorded).
class N {
    multi method m(Int $x where { $x > 0 && N.m(-$x) eq "neg" }) { "pos" }
    multi method m(Int $x) { "neg" }
}
is-deeply (N.m(2), N.m(-2), N.m(3)).List, <pos neg pos>,
    'a nested call of the same multi inside a where clause';
