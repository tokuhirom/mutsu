use Test;

# Assigning to `.first(...)`, `.head` or `.tail` refuses an immutable target
# with X::Assignment::RO, as rakudo does: a `first` that matches nothing
# leaves `Nil`, and a bare element of a `List` is not a container (#20661).

plan 10;

my @a = 1, 2, 3;
throws-like { @a.first(* > 100) = 5 }, X::Assignment::RO,
    message => 'Cannot modify an immutable Nil value',
    'first with no match refuses the assignment';
is-deeply @a, [1, 2, 3], '... and writes nothing';

my $l = (1, 2, 3);
throws-like { $l.head = 9 }, X::Assignment::RO,
    message => 'Cannot modify an immutable Int (1)',
    'head of an immutable List refuses the assignment';
throws-like { $l.tail = 9 }, X::Assignment::RO,
    message => 'Cannot modify an immutable Int (3)',
    'tail of an immutable List refuses the assignment';
throws-like { (1, 2, 3).first(* > 1) = 7 }, X::Assignment::RO,
    message => 'Cannot modify an immutable Int (2)',
    'first on an immutable List refuses the assignment';

@a.head = 7;
@a.tail = 8;
@a.first(* == 2) = 0;
is-deeply @a, [7, 0, 8], 'an Array still takes head, tail and first assignments';

my $x = 2;
my $m = (1, $x);
$m.tail = 5;
is $x, 5, 'a container element of a List is written through by tail';
my $y = 1;
my $n = ($y, 2);
$n.head = 6;
is $y, 6, '... and by head';
my $z = 3;
my $o = (1, $z);
$o.first(* == 3) = 4;
is $z, 4, '... and by first';

my $arr = [1, 2, 3];
$arr.head = 9;
is-deeply $arr, [9, 2, 3], 'an itemized Array takes the assignment';
