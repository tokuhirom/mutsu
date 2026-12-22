use Test;

# A Seq that is not held in a Scalar is listed where it is stored (#23096).

plan 21;

sub s { (1..3).map(* + 1) }

given s() { my @a = $_; is-deeply @a, [2, 3, 4], 'the topic of given is the Seq itself' }
given s() { my @a; @a = $_; is-deeply @a, [2, 3, 4], '... for an assignment too' }
given s() { is-deeply [$_], [2, 3, 4], '... and in an array composer' }
with s() { my @a = $_; is-deeply @a, [2, 3, 4], 'the topic of with' }
for (s(),) { my @a = $_; is-deeply @a, [2, 3, 4], 'the topic of for' }
s() andthen { my @a = $_; is-deeply @a, [2, 3, 4], 'the topic of andthen' }();
is-deeply { my @a = $_; @a }(s()), [2, 3, 4], 'the topic of a block call';
is-deeply (s(),).map({ my @a = $_; @a.elems }).List, (3,), 'the topic of map';
given gather { take 1; take 2 } { my @a = $_; is-deeply @a, [1, 2], 'a gather' }
given 1 ... 3 { my @a = $_; is-deeply @a, [1, 2, 3], 'a sequence' }
my $held = s();
given $held { my @a = $_; is @a.elems, 1, 'the topic is the Scalar the Seq is in' }
given s() { my $x = $_; my @a = $x; is @a.elems, 1, 'a $ variable makes it an item' }

my %h = a => [0, 0], b => {};
%h<a>[0, 1] = s();
is-deeply %h<a>, $[2, 3], 'a slice of a nested array takes the elements';
%h<b><x y> = s();
is-deeply %h<b>, ${ x => 2, y => 3 }, 'a slice of a nested hash';
my @n = [0, 0],;
my $runs = 0;
@n[0][0, 1] = (1..*).map({ $runs++; $_ });
is-deeply @n[0], $[1, 2], 'an endless Seq fills the slice';

class A { has @.a; submethod BUILD(:@!a) { } }
is-deeply A.new(a => s()).a, [2, 3, 4], 'an attribute bound in BUILD is an Array of a Seq';
is-deeply A.new(a => 1..3).a, [1, 2, 3], '... of a Range';
is-deeply A.new(a => (1, 2)).a, [1, 2], '... of a List';
class M { has %.a; submethod BUILD(:%!a) { } }
my $m = M.new(a => Map.new((x => 1)));
is $m.a.^name, 'Hash', 'a Map becomes a Hash';
$m.a<y> = 2;
is $m.a.elems, 2, '... that takes new keys';
class P { has @.a; method m(@!a) { } }
my $p = P.new;
$p.m(s());
is-deeply $p.a, [2, 3, 4], 'a positional attribute parameter';
