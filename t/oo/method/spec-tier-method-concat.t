# `~` in a compiled method body (ADR-22989).
#
# Every method runs often enough to be compiled. `use Test` would keep light
# sub calls off the tier, so the assertions print their own TAP.

my $n = 0;
sub check($got, $expected, $name) {
    $n++;
    if $got eqv $expected { say "ok $n - $name" }
    else {
        say "not ok $n - $name";
        say "# got {$got.raku}, expected {$expected.raku}";
    }
}

class Shown { has $.t; method Str { "shown $!t" } }
class Plain { }
class A {
    has $.p = 'x';
    method two($a, $b) { $a ~ $b }
    method chain($a, $b) { $!p ~ '|' ~ $a ~ '|' ~ $b ~ '|' ~ $!p }
    method key(@a, $flag, $type) {
        my $key = @a>>.WHICH.join('|') ~ '|' ~ $flag.WHICH ~ '|' ~ $type.WHICH;
        $key
    }
    method twice($a) { my $s = $a ~ 'b'; my $t = $s ~ 'c'; $s ~ ',' ~ $t }
    method loop-build($k) { my $s = ''; for ^$k { $s = $s ~ $_ }; $s }
}

sub last-of(&f) { my $r; $r = f() for ^400; $r }

my $a = A.new;
check last-of({ $a.two('a', 'b') }), 'ab', 'two strings';
check last-of({ $a.chain('é', 3) }), 'x|é|3|x', 'a chain';
check last-of({ $a.twice('a') }), 'ab,abc', 'a joined string keeps its value';
check last-of({ $a.loop-build(12) }), '01234567891011', 'in a loop';
check last-of({ $a.key([1, 2e0], False, Num) }).subst(/U\d+/, 'U'), 'Int|1|Num|2|Bool|0|Num|U', 'object identities';

# The same compiled body over other operands.
check $a.two(1, 2.5e0), '12.5', 'Int and Num';
check $a.two("e", "\x[301]"), "\x[e9]", 'the join forms one grapheme';
check $a.two("e", "\x[301]").chars, 1, 'of one character';
check $a.two(1/4, True), '0.25True', 'Rat and Bool';
check $a.two(Shown.new(t => 1), '!'), 'shown 1!', 'an object with a Str';
check $a.two([1, 2], (3, 4)), '1 23 4', 'lists';
check $a.two(('a' | 'b'), 'c').gist, 'any(ac, bc)', 'a junction';
check $a.two(Blob.new(1), Blob.new(2)), Blob.new(1, 2), 'two Blobs';
check $a.two(<5>, 6), '56', 'an allomorph';
check $a.key([], True, Plain).starts-with('|Bool|1|Plain|'), True, 'a class of the program';

say "1..$n";
