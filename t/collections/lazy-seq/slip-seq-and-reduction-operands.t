use v6;
use Test;

# Small regressions the ecosystem sweep of 2026-12-26 found.

plan 10;

# A Slip bound to a sigilless parameter is iterated (#24713).
class Heap {
    has @!items;
    method !insert(Mu \value --> Nil) { @!items[@!items.elems] = value }
    method !insert-all(\values) { self!insert($_) for values; self }
    method push(Slip \values) { self!insert-all(values); @!items.elems }
}
my $slip = slip(3, 1, 2);
is Heap.new.push($slip), 3, 'a Slip passed on through two raw parameters';
my \alias = $slip;
my $count = 0;
$count++ for alias;
is $count, 3, 'and behind a sigilless name';
my $item = (1, 2).item;
my \held = $item;
$count = 0;
$count++ for held;
is $count, 1, 'an itemized list behind a sigilless name is one item';

# A list-associative user operator gets every operand of a reduction (#24729).
multi sub infix:<(|)>(Range $a, Range $b) { 'two' }
multi sub infix:<(|)>(**@r where { @r.elems > 2 && $_.all ~~ Range }) is assoc<list> {
    'all ' ~ @r.elems
}
is ([(|)] 1..4, 6..10, 3..7), 'all 3', 'a reduction';
is ((1..4) (|) (6..10) (|) (3..7)), 'all 3', 'and the chain it stands for';
is ([(|)] 1..4, 6..10), 'two', 'two operands take the two-operand candidate';
is-deeply ([(|)] 1, 2, 3), set(1, 2, 3), 'other operands the builtin';

# Containers of a list are looked through when a Seq in it is read (#24728).
my $seq = (1, 2).map(* + 1);
is-deeply ($seq, 5).flat.elems, 2, 'a Seq in a `$` stays one item for .flat';
is-deeply (('a', (1, 2).map(* + 1)).flat).List, ('a', 2, 3), 'a bare one is spliced';
sub handlers($first, :$given) {
    ($first, (1, 2).map(* + 1)).flat.grep(*.defined).elems
}
is handlers('a'), 3, 'and beside a parameter';
