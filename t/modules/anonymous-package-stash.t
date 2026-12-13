use Test;

# An anonymous type declaration is installed nowhere: rakudo lists none in
# GLOBAL:: or the enclosing package's stash, while the type itself still
# works and keeps its display name (#21636). Checked against rakudo 2026.11.
plan 10;

my $c = class { method hi { 'hi' } };
my $r = role { method r { 'r' } };
my $g = grammar { token TOP { a } };
my $f = anon class Foo { method n { 1 } };
my $fr = anon role FooRole { };

class Named { }
module M { our $x = class { }; class N { } }

is GLOBAL::.keys.sort.join(','), 'M,Named', 'GLOBAL:: lists only the named declarations';
is OUR::.keys.sort.join(','), 'M,Named', 'so does OUR::';
is M::.keys.sort.join(','), '$x,N', 'a package stash leaves out an anonymous class declared in it';
nok GLOBAL::<Foo>:exists, 'a named anon class is not a GLOBAL member';
nok GLOBAL::<FooRole>:exists, 'nor is a named anon role';

is $c.new.hi, 'hi', 'the anonymous class still works';
is $c.^name, '<anon|1>', 'and keeps its anonymous name';
is ($c.new but $r).r, 'r', 'the anonymous role still mixes in';
ok $g.parse('a'), 'the anonymous grammar still parses';
is "{$f.new.n} {$f.^name}", '1 Foo', 'a named anon class keeps its name';
