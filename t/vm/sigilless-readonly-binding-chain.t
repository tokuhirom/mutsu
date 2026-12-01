use Test;

# A sigilless parameter bound to a container cell on the light call path
# asks the cell's binding chain whether the variable is a read-only binding
# (`my $x := 5`). The walk reads each cell's decision in place and follows
# only a cell that holds another cell: every chain shape must still answer as
# the general binder does.

plan 8;

sub set-it(\a) { a = 'set' }
sub read-it(\a) { a }

# A plain writable scalar: one cell, written through.
my $w = 1;
set-it($w);
is $w, 'set', 'a writable scalar is written through a sigilless parameter';

# A read-only binding: the write is refused.
my $r := 5;
throws-like { set-it($r) }, Exception, 'a read-only binding refuses the write';
is $r, 5, 'the read-only binding keeps its value';

# A hash value: its container is written through.
my %h = a => 1;
set-it(%h<a>);
is %h<a>, 'set', 'a hash element is written through';
for %h.pairs { set-it(.value) }
is %h<a>, 'set', 'a pair value from .pairs is written through';

# A scalar bound to another scalar: a chain of two cells.
my $inner = 'in';
my $outer := $inner;
set-it($outer);
is $inner, 'set', 'a bound scalar writes the variable it is bound to';

# Many calls over container arguments, reading only.
my @a = 1..100;
my $sum = 0;
$sum += read-it($_) for @a;
is $sum, 5050, 'reads through array element containers';
my $n = 0;
$n += read-it(.value) for (^50).map({ $_ => $_ }).Hash.pairs;
is $n, 1225, 'reads through hash value containers';
