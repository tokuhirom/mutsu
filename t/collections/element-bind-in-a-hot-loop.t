use Test;

# `$d[$i] := ...` in a loop that runs often enough to be compiled does what the
# first runs of the loop do.
plan 31;

my $n = 3000;

sub refused(&store) { try { store(); return 'stored' }; $!.^name }

sub code-variable() {
    my &f := { 42 };
    my $d = [];
    $d[$_] := &f for 0..$n;
    $d
}
{
    my $d = code-variable;
    is $d.elems, $n + 1, 'every element is bound';
    ok $d[0] === $d[$n], '... to the same code object';
    is $d[$n](), 42, '... which can be called';
    is refused({ $d[0] = 1 }), refused({ $d[$n] = 1 }), 'the first and the last refuse an assignment alike';
    is refused({ $d[$n] = 1 }), 'X::AdHoc', '... as a read-only element';
    $d[$n] := 5;
    is $d[$n], 5, '... and can be bound again';
}

sub assigned-code() {
    my &f = { 1 };
    my $d = [];
    for 0..$n { $d[$_] := &f; &f = { 2 } if $_ == $n - 1 }
    $d
}
{
    my $d = assigned-code;
    is $d[0](), 2, 'elements share the container of an assignable code variable';
    is $d[$n](), 2, '... to the end of the loop';
}

sub parameter(&f) { my $d = []; $d[$_] := &f for 0..$n; $d }
is parameter({ 7 })[$n](), 7, 'a code parameter';

sub declared() { my $s = 0; my sub f($x) { $s = $x; $s + 1 }; my $d = []; $d[$_] := &f for 0..$n; $d }
is declared()[$n](4), 5, 'a sub declared in the routine';

sub element() {
    my $d = [1, 2, 3];
    for 0..$n -> $i { $d[$i + 3] := $d[$i] }
    $d[0] = 'x';
    $d
}
{
    my $d = element;
    is $d[3], 'x', 'an element bound to another shares its container';
    is $d[$n + 3 - ($n + 3) % 3], 'x', '... all along';
    is $d[1, 4, 7].join, '222', '... and the others keep theirs';
}

sub scalar() { my $v = 1; my $d = []; $d[$_] := $v for 0..$n; $v = 9; $d }
is scalar()[0, $n].join(' '), '9 9', 'a scalar variable shares its container';

sub fresh() { my $d = []; for 0..$n -> $i { my $v = $i; $d[$i] := $v; $v++ }; $d }
is fresh()[0, 1, $n].join(' '), "1 2 {$n + 1}", 'a variable of the loop body has a container for each run';

sub readonly($v) { my $d = []; $d[$_] := $v for 0..$n; $d }
is refused({ readonly(3)[$n] = 1 }), 'X::AdHoc', 'a read-only parameter gives a read-only element';

sub literal() { my $d = []; $d[$_] := 5 for 0..$n; $d }
is refused({ literal()[$n] = 1 }), 'X::AdHoc', 'so does a literal';

sub term() { my $d = []; my $v = 1; my \t = $v; $d[$_] := t for 0..$n; $v = 6; $d }
is term()[$n], 6, 'a term names the container it was bound to';

sub overwrite() { my &f := { 3 }; my $d = [0 xx $n + 1]; $d[$_] := &f for 0..$n; $d }
is overwrite()[$n](), 3, 'an element that held a value is replaced';

sub rebound() {
    my $v = 1; my &f := { 3 };
    my $d = []; $d[$_] := $v for 0..$n; $d[$_] := &f for 0..$n;
    "$v {$d[$n]()}"
}
is rebound(), '1 3', 'a bound element is bound to something else, not written through';

sub shared() { my &f := { 3 }; my $d = []; my @a := $d; $d[$_] := &f for 0..$n; @a.elems }
is shared(), $n + 1, 'another name of the array sees the elements';

sub negative() { my &f := { 3 }; my $d = [1, 2]; my $c = 0; for 0..$n { try { $d[* - 1 - 2] := &f; CATCH { default { $c++ } } } }; $c }
is negative(), $n + 1, 'an index before the start is refused each time';

sub typed() { my &f := { 3 }; my Int @a; my $d := @a; my $c = 0; for 0..$n { try { $d[0] := &f; CATCH { default { $c++ } } } }; $c }
is typed(), $n + 1, 'a typed array refuses a value of another type';

class Slots { has @.log; method BIND-POS($i, \v) { @!log.push($i); v }; method AT-POS($i) { $i } }
sub object() { my &f := { 3 }; my $d = Slots.new; $d[$_] := &f for 0..$n; $d.log.elems }
is object(), $n + 1, 'an object is bound through its BIND-POS';

role Loud { method BIND-POS($i, \v) { $*binds++; callsame } }
sub composed() { my $*binds = 0; my &f := { 3 }; my $d = [] but Loud; $d[$_] := &f for 0..$n; $*binds }
is composed(), $n + 1, 'an array with a role goes through the BIND-POS of the role';

sub in-other-kind() { my &f := { 3 }; my $d = {}; my $c = 0; for 0..$n { $d{$_} := &f }; $d.elems }
is in-other-kind(), $n + 1, 'a hash is bound by key';

sub answered() { my &f := { 3 }; my $d = []; my $s = 0; for 0..$n { $s += ($d[$_] := &f)() }; $s }
is answered(), 3 * ($n + 1), 'the answer of a bind is the bound value';

# An index there is no room for is an exception, not the end of the process.
{
    my &f = { 1 };
    for (2**62, 'constant', -> $far { my $d = []; for ^3000 -> $i { $d[$i == 2999 ?? $far !! 0] := &f } }),
        (2**62, 'element',  -> $far { my $d = []; my $s = [1]; for ^3000 -> $i { $d[$i == 2999 ?? $far !! 0] := $s[0] } })
        -> ($far, $what, &run) {
        my $caught = False;
        { run($far); CATCH { default { $caught = True } } }
        ok $caught, "a bind far past any array dies ($what)";
    }
    my $d = [];
    for ^3000 -> $i { $d[$i == 2999 ?? 200_000 !! 0] := &f }
    is $d.elems, 200_001, 'a bind far past the end grows the array';
    is $d[200_000](), 1, 'and is stored there';
}
