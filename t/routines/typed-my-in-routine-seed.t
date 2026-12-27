use Test;
use MONKEY-SEE-NO-EVAL;

# A routine's own typed `my` starts at its type object, whatever else in the
# program has that name: a file or package variable, a parameter, a caller's
# variable, or the same variable of an earlier call.

plan 17;

my Str $s = 'file';
our Int $o = 5;

sub fresh { my Str $s; my $seen = $s.raku; $s = 'mine'; $seen }
is fresh() ~ fresh(), 'StrStr', 'unset at the start of each call';
is $s, 'file', 'the file variable keeps its value';

sub captured {
    my Str $s;
    my sub add { $s = ($s // '') ~ 'x' }
    my $before = $s.raku;
    add; add;
    "$before $s"
}
is captured(), 'Str xx', 'one a nested sub writes';
is captured(), 'Str xx', '... again';
is $s, 'file', '... and the file variable keeps its value';

sub over-our { my Int $o; my sub get { $o }; my $r = get.raku; $o = 1; "$r {get}" }
is over-our(), 'Int 1', 'over an `our` variable';
is $o, 5, '... which keeps its value';

package P {
    our Int $n = 3;
    our sub f { my Int $n; my &g = { $n }; my $r = g().raku; $n = 8; "$r {g()} $P::n" }
}
is P::f(), 'Int 8 3', 'over a package variable';

sub depth($d) { my Int $v; my &r = { $v }; depth($d - 1) if $d; my $b = r().raku; $v = $d; "$b {r()}" }
is depth(3), 'Int 3', 'in a recursive routine';

sub inner-block {
    my Int $v = 1;
    my @r;
    for ^2 { my Int $v; my &g = { $v }; @r.push: g().raku; $v = 7; @r.push: g() }
    @r.push: $v;
    @r.join(' ')
}
is inner-block(), 'Int 7 Int 7 1', 'in a loop body over an outer one';

sub by-name { my Int $z; my $r = EVAL('$z').raku; $z = 4; "$r {EVAL('$z')}" }
is by-name(), 'Int 4', 'read by name';

sub placeholder { my Int $x; my &b = { $^x + 1 }; my $r = b(2); "{$x.raku} $r" }
is placeholder(), 'Int 3', 'beside a placeholder of the same name';

sub closures { (^2).map: { my Int $c; my &get = { $c }; my &set = -> $v { $c = $v }; (&get, &set) } }
my ($a, $b) = closures().map(*.List);
$a[1](5);
is $a[0]().raku, '5', 'each closure has its own variable';
is $b[0]().raku, 'Int', '... which starts unset';

sub threaded { my Int $t; my $p = start { $t = 9 }; await $p; $t }
is threaded(), 9, 'one another thread writes';

class C { has $.v; method m { my Str $s = $!v; my sub get { $s }; get } }
is C.new(v => 'a').m, 'a', 'in a method, with an initializer';
throws-like { C.new(v => 1).m }, X::TypeCheck::Assignment, '... of the wrong type';
