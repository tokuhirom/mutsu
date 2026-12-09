use Test;

# Buf.subbuf-rw answers a write-through Proxy on every call route: a buffer in
# a variable, one held in an array element, and a dynamic name.

my $b = Buf.new(1, 2, 3, 4);
is $b.subbuf-rw(1, 2), Buf.new(2, 3), 'read as an rvalue';
my $p := $b.subbuf-rw(1, 2);
$p = Buf.new(9);
is $b, Buf.new(1, 9, 4), 'a bound proxy writes through (variable)';

my $m = 'subbuf-rw';
my $q := $b."$m"(0, 1);
$q = Buf.new(7, 7);
is $b, Buf.new(7, 7, 9, 4), 'a bound proxy writes through (dynamic name)';

my @a = Buf.new(5, 6);
my $r := @a[0].subbuf-rw(0, 1);
$r = Buf.new(8);
is @a[0], Buf.new(8, 6), 'a bound proxy writes through (array element)';

$b.subbuf-rw(0, 1) = Buf.new(1);
is $b, Buf.new(1, 7, 9, 4), 'assignment to the call';
is $b.subbuf-rw, Buf.new(1, 7, 9, 4), 'no arguments: the whole buffer';

done-testing;
