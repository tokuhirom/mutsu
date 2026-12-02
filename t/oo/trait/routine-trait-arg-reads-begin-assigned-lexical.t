use Test;

# A routine trait's argument is evaluated when the routine is declared, at
# BEGIN time, so it sees what an earlier BEGIN stored into an outer lexical.
# Native::FindVersion's t/01-basic.t computes a library version in a BEGIN
# and passes it as `is native($lib-name, $version)` (#19878). Every expected
# value was checked against rakudo.

plan 6;

my @seen;
multi trait_mod:<is>(Routine $r, :$probe!) { @seen.push: $probe }

my $version;
BEGIN { $version = v1.2 }
sub f() is probe($version) { }
is @seen[0], v1.2, 'a trait argument reads a BEGIN-assigned lexical';

my $count = 5;
BEGIN { $count = 7 }
sub g() is probe($count) { }
is @seen[1], 7, 'the BEGIN-time value, not the run-time initializer';

my $name;
BEGIN { $name = 'gcc_s' }
sub h() is probe(($name, $version)) { }
is-deeply @seen[2].List, ('gcc_s', v1.2), 'a list argument holds both values';

my $lib = 'c';
BEGIN { $lib = 'm' }
multi trait_mod:<is>(Routine $r, :$lib-arg!) { $r.^name; @seen.push: $lib-arg ~ '!' }
sub k() is lib-arg($lib) { 42 }
is @seen[3], 'm!', 'a second trait candidate reads it too';

sub outer() {
    my $local = 'inner';
    my sub m() is probe($local) { }
    $local
}
is outer(), 'inner', 'a lexical sub with a trait inside a routine still runs';

is $version, v1.2, 'the variable keeps its BEGIN value at run time';
