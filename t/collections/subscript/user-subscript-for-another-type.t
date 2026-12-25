# A user `postcircumfix:<[ ]>` for one class leaves the stores into plain
# arrays to CORE. (Candidates that take arrays:
# t/lang/operators/user-postcircumfix-index-assign.t.)
use Test;

plan 16;

class Grid {
    has @.cells = 1, 2, 3;
}
multi sub postcircumfix:<[ ]>(Grid:D $g, $i) { $g.cells[$i] * 10 }

sub fill($n) {
    my @a;
    for ^$n -> $i { @a[$i] = $i * 2 }
    @a
}
is fill(300).sum, 300 * 299, 'stores into a plain array';
is Grid.new[1], 20, 'the user candidate answers for its own class';

sub gap() { my @a; for ^40 { @a[3] = $_ }; @a }
is-deeply gap(), [Any, Any, Any, 39], 'a store past the end';

sub captured() {
    my @a;
    my &put = -> $i, $v { @a[$i] = $v };
    put($_, $_ + 1) for ^50;
    @a[^50].sum
}
is captured(), 1275, 'stores through a closure';

sub typed() { my Int @a; for ^40 -> $i { @a[$i] = $i }; @a }
is typed().sum, 780, 'a typed array';
throws-like { my Int @a; for ^40 -> $i { @a[$i] = $i < 39 ?? $i !! 'x' } },
    X::TypeCheck::Assignment, 'a typed array still checks its elements';

class Rows {
    has @!r;
    method put($i, $v) { @!r[$i] = $v }
    method sum { @!r.sum }
}
my $rows = Rows.new;
$rows.put($_ % 7, $_) for ^400;
is $rows.sum, (393 .. 399).sum, 'stores into an attribute';

sub fixed() { my @a := (1, 2, 3); @a[0] = 9; @a }
dies-ok { fixed() }, 'a List still refuses a store';

sub hash-row() {
    my %h = a => [0, 0, 0];
    for ^60 -> $i { %h<a>[$i % 3] = $i }
    %h<a>
}
is-deeply hash-row(), [57, 58, 59], 'stores into a row of a hash';
is Grid.new[2], 30, 'the user candidate still answers';

# Loops over arrays run to the same result with the candidate in reach.
sub dot(@a, @b, $n) { my $s = 0; for ^$n -> $i { for ^$n -> $j { $s += @a[$i] * @b[$j] } }; $s }
is dot((1 .. 60).Array, (1 .. 60).Array, 60), 1830 ** 2, 'reads in a nested loop';
sub grid($n) { my @g = [1, 2, 3] xx $n; my $s = 0; for ^$n -> $i { for ^3 -> $j { $s += @g[$i][$j] } }; $s }
is grid(200), 1200, 'reads of rows';
sub squares($n) { my @a; my $i = 0; while $i < $n { @a[$i] = $i * $i; $i++ }; @a }
is squares(300).sum, (^300).map(* ** 2).sum, 'stores in a while loop';

# A role composed onto an array is a type a candidate can name.
role Tenfold { }
multi sub postcircumfix:<[ ]>(Tenfold:D $t, Int:D $i) { $t.AT-POS($i) * 10 }
sub total(@a, $n) { my $s = 0; for ^$n -> $i { $s += @a[$i] }; $s }
my @plain = 1 .. 100;
my @tens = 1 .. 100;
@tens does Tenfold;
is total(@plain, 100), 5050, 'a plain array';
is total(@tens, 100), 50500, 'an array with the role';
is total(@plain, 100), 5050, 'the plain array again';
