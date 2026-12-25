# A user `postcircumfix:<[ ]>` for one class leaves the stores into plain
# arrays to CORE. (Candidates that take arrays:
# t/lang/operators/user-postcircumfix-index-assign.t.)
use Test;

plan 10;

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
