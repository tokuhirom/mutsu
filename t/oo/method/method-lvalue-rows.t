use Test;

# `$value.method(...) = $v` for a built-in `rw` method of a value receiver is
# an lvalue row found along the receiver's owners (ADR-11276 §9.240):
# `Any`'s `first`/`head`/`tail`, `Pair.value`, `Cool.substr-rw` and
# `Buf.subbuf-rw`.

plan 15;

my @a = 1, 2, 3;
@a.head = 10;
@a.tail = 30;
is @a, [10, 2, 30], '@a.head = ... / @a.tail = ...';
@a.first(* == 2) = 20;
is @a, [10, 20, 30], '@a.first(matcher) = ...';
my $m = 'head';
@a."$m"() = 0;
is @a, [0, 20, 30], 'a dynamic name';

my $s = 'hello';
$s.substr-rw(0, 1) = 'J';
is $s, 'Jello', 'Str.substr-rw';
my $n = 12345;
$n.substr-rw(1, 2) = 'xy';
is $n, '1xy45', 'an Int is Cool';

my $b = Buf.new(1, 2, 3);
$b.subbuf-rw(0, 1) = Buf.new(9);
is $b.list, (9, 2, 3), 'Buf.subbuf-rw';
my $b8 = buf8.new(1, 2, 3);
$b8.subbuf-rw(1, 1) = buf8.new(7, 7);
is $b8.list, (1, 7, 7, 3), 'buf8 answers its generic Buf row';
my $blob = Blob.new(1, 2);
throws-like { $blob.subbuf-rw(0, 1) = Blob.new(9) }, X::Method::NotFound,
    'a Blob has no subbuf-rw';

my $x = 5;
my $p = (a => $x);
$p.value = 6;
is $x, 6, 'Pair.value writes through to the bound variable';
my %h = a => 1;
for %h.pairs -> $q { $q.value = 2 }
is %h<a>, 2, 'a hash pair writes through to the hash';
my @arr = 1, 2;
my $pa = (k => @arr);
$pa.value = (3, 4);
is @arr, [3, 4], 'an Array value is assigned into';
my $pb = (1 => 'a');
throws-like { $pb.value = 'z' }, X::Assignment::RO, 'a bare value is read-only';
my $bh = BagHash.new(<a a b>);
for $bh.pairs { .value = 5 if .key eq 'a' }
is $bh<a>, 5, 'a BagHash weight';
my $vn = 'value';
my $y = 1;
my $py = (k => $y);
$py."$vn"() = 2;
is $y, 2, 'Pair.value through a dynamic name';

my @e;
dies-ok { @e.head = 1 }, 'an empty array has no head to assign';
