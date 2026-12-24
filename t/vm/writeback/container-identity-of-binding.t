use Test;

# `(my $e := X) =:= X` compares the container that was bound (#23813).

plan 10;

my @b = 1, 2;
ok (my $e := @b[1]) =:= @b[1], 'a declaration that binds an element';
is $e, 2, 'declares the variable';
my $f;
ok ($f := @b[0]) =:= @b[0], 'a binding';
nok ($f := @b[0]) =:= @b[1], 'to another element';
my %h = a => 1;
ok (my $g := %h<a>) =:= %h<a>, 'an element of a hash';
my $s = 3;
ok (my $i := $s) =:= $s, 'a variable';
nok (my $j = $s) =:= $s, 'an assignment makes no such pair';

my @seen;
my $it = (1, 2).iterator;
loop {
    last if (my \pulled := $it.pull-one) =:= IterationEnd;
    push @seen, pulled;
    last if @seen > 5;
}
is @seen, (1, 2), 'a term bound to IterationEnd is IterationEnd';
@seen = ();
$it = (1, 2).iterator;
loop {
    last if (my $pulled := $it.pull-one) =:= IterationEnd;
    push @seen, $pulled;
    last if @seen > 5;
}
is @seen, (1, 2), 'so is a variable';
my $e2 = 4;
ok (my \term := $e2) =:= $e2, 'a term bound to a variable is its container';
