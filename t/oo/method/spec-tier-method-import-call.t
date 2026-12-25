# Calls of imported subs and multis from a compiled method body (ADR-22989):
# the name is looked up through the lexical import, and the call then runs the
# routine, the family's plan, or the built-in no import hides.
#
# `use Test` turns the direct sub call of a compiled body off, so this file
# prints its own TAP.

my $n = 0;
my $failed = 0;
sub check($got, $expected, $what) {
    $n++;
    my $ok = $got eqv $expected;
    $failed++ unless $ok;
    say ($ok ?? 'ok' !! 'not ok') ~ " $n - $what";
    say "# got $got.raku(), expected $expected.raku()" unless $ok;
}

use lib $?FILE.IO.parent(4).child('t/fixtures/spec-tier-import-call/lib');
use SpecTierImports;

class A {
    has $.p = 1e0;
    method zero($x)    { near-zero($x) ?? 0 !! $x }
    method count($x)   { my $r = counted($x); $r * 2 }
    method early($x)   { my $r = early($x); $r + 1 }
    method num($x)     { my $r = as-num($x, $.p); $r * 2 }
    method num1($x)    { my $r = as-num($x); $r * 2 }
    method kind($x)    { my $k = kind($x); "<$k>" }
    method pure($x)    { my $e = exp($x); $e + 1 }
    method nested($x)  { my $r = counted(early($x)); $r }
    method caught($x)  { my $r = 0; try { $r = dies-on-seven($x) }; $r }
    method seven($x)   { my $r = dies-on-seven($x); $r + 1 }
}
# A second caller of the same family, from another package.
class B {
    has $.p = 2e0;
    method num($x)     { my $r = as-num($x, $.p); $r * 3 }
}
class Hidden {
    use SpecTierImports :shadow;
    method call($x)    { my $e = exp($x); "[$e]" }
}

my $a = A.new;
my $b = B.new;

check (^400).map({ $a.zero($_ %% 2 ?? 0e0 !! 1) }).sum, 200, 'an imported predicate';
my $before = calls();
check (^400).map({ $a.count($_) }).sum, 160400, 'an imported sub';
check calls() - $before, 400, '... runs once per call';
check (^400).map({ $a.early($_ - 200) }).sum, 40000, 'an imported sub that returns early';
check (^400).map({ $a.num($_) + $b.num($_) }).sum, 399000e0, 'one family called from two packages in turn';
check (^400).map({ $a.num1($_) }).sum, 159600e0, 'a family called with one argument';
check (^400).map({ $a.kind($_) }).Bag, bag(|('<int>' xx 101), |('<big>' xx 299)), 'a where clause is asked per call';
check $a.kind('x'), '<str>', '... and so is the type';
check (^400).map({ $a.pure(0) }).sum, 800e0, 'a built-in with the import in scope';
check (^400).map({ Hidden.call($_) }).tail, '[mine 399]', 'an import that hides the built-in';
check (^400).map({ $a.nested($_) }).sum, 160000, 'a call in an argument';
check (^400).map({ $a.caught($_ % 10) }).sum, 40 * 38, 'a sub that dies inside try';
{
    my $message = '';
    for ^400 { $a.seven($_ == 399 ?? 7 !! 1); CATCH { default { $message = .message } } }
    check $message, 'seven', 'a sub that dies reaches the caller';
}
{
    my $message = '';
    { $a.kind(1.5); CATCH { default { $message = .^name } } }
    check $message, 'X::Multi::NoMatch', 'no candidate matches';
}
say "1..$n";
exit $failed ?? 1 !! 0;
