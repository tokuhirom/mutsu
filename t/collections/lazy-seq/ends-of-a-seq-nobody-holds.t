# `.sort.head` and its like read a Seq nobody else holds. Without Test, whose
# loading keeps some calls off the short paths.
say '1..26';
my $n = 0;
sub is($got, $want, $what) { $n++; say ($got eqv $want ?? '' !! 'not ') ~ "ok $n - $what"; note "got {$got.raku} want {$want.raku}" unless $got eqv $want }
class C {
    has @.l;
    method least { @!l.sort.head }
    method most  { @!l.sort.tail }
    method one   { @!l.sort.first }
    method count { @!l.sort.elems }
    method long  { @!l.sort(-*).head }
    method set($v) { @!l.sort.head = $v; @!l }
    method back  { @!l.reverse.head }
}
my %seen;
my $o = C.new(l => [3, 1, 2]);
my $e = C.new(l => []);
for ^400 {
    %seen{($o.least, $o.most, $o.one, $o.count, $o.long, $o.back).raku}++;
    %seen{($e.least, $e.most, $e.one, $e.count).raku}++;
}
is %seen{(1, 3, 1, 3, 3, 2).raku}, 400, 'the ends of a sorted array';
is %seen{(Nil, Nil, Nil, 0).raku}, 400, 'the ends of an empty one';
is %seen.elems, 2, 'and nothing else';
is $o.l, [3, 1, 2], 'the array keeps its order';

my @a = 3, 1, 2;
my $least = @a.sort.head;
$least = 9;
is @a, [3, 1, 2], 'the element is copied by an assignment';
my $s = @a.sort;
is $s.head, 1, 'head of a kept Seq';
is (try { $s.head; 'read' }) // 'consumed', (try { my $t = (3, 1, 2).sort; $t.head; $t.head; 'read' }) // 'consumed', 'a second read of it';
my $c = @a.sort.cache;
is $c.head, 1, 'head of a cached one';
is $c.tail, 3, '... and tail';
is $c.elems, 3, '... and elems';
is @a.map(* + 1).head, 4, 'head of a map';
is @a.map(* + 1).elems, 3, 'elems of a map';
is @a.grep(* > 1).tail, 2, 'tail of a grep';
is (1..Inf).map(* * 2).head, 2, 'head of an endless map';
is <b a>.sort.head, 'a', 'head of sorted words';
is ([1, 2], [0, 5]).sort.head, [0, 5], 'an element that is an Array';
is ([1, 2], [0, 5]).sort.head.elems, 2, '... with its own elems';
is @a.sort.head.WHAT.^name, 'Int', 'its type';
is (@a.sort.head) + 1, 2, 'as an operand';
is @a.sort.head(2).List, (1, 2), 'head with a count';
is @a.sort.tail(2).List, (2, 3), 'tail with a count';
my %h = b => 1, a => 2;
is %h.sort.head, (a => 2), 'head of a sorted hash';
is %h.keys.sort.head, 'a', 'head of sorted keys';
is @a.sort.first(* > 1), 2, 'first with a matcher';
my @w = 3, 1, 2;
@w.sort.head++;
is @w, [3, 2, 2], 'the element itself can be written';
is C.new(l => [3, 1, 2]).set(8), [3, 8, 2], 'also in a method';
