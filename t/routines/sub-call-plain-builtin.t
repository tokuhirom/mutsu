# A built-in routine called on plain values takes a short way to its answer
# (#18028). What it must not skip: a routine of the same name that appears
# later or only in some scope, a wrap, and the arguments it is not made for.
use Test;

plan 26;

sub each-kind(*@v) { @v.map({ defined $_ }).join(' ') }
for ^3 {
    is each-kind(1, 'a', 1.5, 2e0, True, Any, Int, Str, Nil // Mu),
        'True True True True True False False False False', "defined of each kind ($_)";
}

class Plain { has $.x }
class Own { method defined { False } }
class Fall { method FALLBACK($name, |) { "fell to $name" } }
sub is-there($v) { defined $v }
is-there(1) for ^300;
is is-there(Plain.new), True, 'an object';
is is-there(Plain), False, 'its type object';
is is-there(Own.new), False, 'an object with a defined of its own';
is is-there(Fall.new), True, 'an object with a FALLBACK';
is is-there([]), True, 'an empty array';
is is-there({}), True, 'an empty hash';
sub failing { fail 'no' }
my $failure = failing();
is is-there($failure), False, 'a Failure';
$failure.so;
my $unset;
is is-there($unset), False, 'an unset variable';
is (defined any(1, Int)).gist, any(1, Int).defined.gist, 'a Junction';

sub scalar-calls($n, $s) {
    my @r;
    @r.push: abs($n), chr($n.abs + 64), uc($s), ord($s), index($s, 'c'), substr($s, 1, 1);
    @r.join(' ')
}
my $calls;
$calls = scalar-calls(-1, 'abc') for ^300;
is $calls, '1 A ABC 97 2 b', 'several routines in one body';
is scalar-calls(2, 'cab'), '2 B CAB 99 0 a', 'the same with other arguments';

sub no-number($s) { abs($s) }
no-number('-3') for ^300;
is no-number('-3'), 3, 'a string that spells a number';
throws-like { no-number('x') + 1 }, X::Str::Numeric, 'and one that does not';

# A scope that has its own.
sub outer-uc($s) { uc($s) }
is outer-uc('a'), 'A', 'the core routine';
{
    my sub uc($s) { "mine $s" }
    is uc('a'), 'mine a', 'a lexical routine of the same name';
}
{
    my &lc = -> $s { "bound $s" };
    is lc('A'), 'bound A', 'a &name variable';
}
is lc('A'), 'a', 'and the core routine outside';

sub takes(&flip, $s) { flip($s) }
is takes({ "given $^a" }, 'ab'), 'given ab', 'a &name parameter';
is flip('ab'), 'ba', 'and the core routine outside';

# A side effect happens once per call, also in a body that stops after it.
sub seeded($n, $o) {
    srand($n);
    my $a = rand;
    my $kind = $o.^name;
    my $b = rand;
    "$kind {$a != $b}"
}
my $seeded;
$seeded = seeded(42, 1) for ^300;
is $seeded, 'Int True', 'srand in a body that goes on';

sub count-defined(@v) { my $n = 0; for @v -> $v { $n++ if defined $v }; $n }
my $count = 0;
$count += count-defined([1, Int, 'a', Any, Plain.new, Plain]) for ^300;
is $count, 900, 'defined of the items of a loop';

sub joined($sep, $a, $b) { join($sep, $a, $b) }
joined('-', 1, 'a') for ^300;
is joined('-', 1, 'a') ~ joined(0, 1.5, True), '1-a1.50True', 'join of plain values';
is joined('-', [1, 2], (3, 4)), '1 2-3 4', 'and of lists';
