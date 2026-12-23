use Test;

# A `.map`/`.grep`/gather Seq passed to a constructor (or to `.bless`,
# `.clone`, `Pair.new`, `%h.push`) is stored unread: its block runs when the
# value is read. Only an `@` or `%` attribute reads it at once (#23266).
# Each row checks the value and how many times the block had run by then;
# the numbers are rakudo's.

plan 136;

my $n = 0;
sub s($k = 2) { (1..$k).map({ $n++; $_ }) }
sub row($name, &code, $gist, $runs) {
    $n = 0;
    my $value = code();
    is $value.gist, $gist, "$name: value";
    is $n, $runs, "$name: block runs";
}

class E { has $.v; has @.a; has %.h; has Int $.i; has $.d is default(3) }
class B { has $.v; has @.a; submethod BUILD(:$!v, :@!a) { } }
class T { has $.v; has $.w; submethod TWEAK(:$v) { $!w = $v.^name } }
class N { has $.v; method new(*%h) { self.bless(|%h) } }
class P { has $.v; method new($v) { self.bless(:$v) } }
class BP { has $.v; submethod BUILD(:$v) { $!v = $v } }
class RW { has $.v is rw }
class RQ { has $.v is required }
class SQ { has Seq $.v }; class PO { has Positional $.v }; class IT { has Iterable $.v }
class C is E { has $.c }
role R { has $.r }; class RC does R { }

row 'new', { E.new(v => s()); 1 }, '1', 0;
row 'new read', { E.new(v => s()).v.elems }, '2', 2;
row 'new type', { E.new(v => s()).v.^name }, 'Seq', 0;
row 'new List', { E.new(v => s().List).v.^name }, 'List', 0;
row 'new List read', { E.new(v => s().List).v.elems }, '2', 2;
row 'new @', { E.new(a => s()); 1 }, '1', 2;
row 'new @ read', { E.new(a => s()).a }, '[1 2]', 2;
row 'new %', { E.new(h => s()).h }, '{1 => 2}', 2;
row 'new unknown', { E.new(zz => s()); 1 }, '1', 0;
row 'grep', { E.new(v => s().grep(* > 1)); 1 }, '1', 0;
row 'BUILD', { B.new(v => s()); 1 }, '1', 0;
row 'BUILD @', { B.new(a => s()).a }, '[1 2]', 2;
row 'BP', { BP.new(v => s()); 1 }, '1', 0;
row 'BP read', { BP.new(v => s()).v.elems }, '2', 2;
row 'TWEAK', { T.new(v => s()).w }, 'Seq', 0;
row 'N', { N.new(v => s()); 1 }, '1', 0;
row 'N read', { N.new(v => s()).v.sum }, '3', 2;
row 'P', { P.new(s()); 1 }, '1', 0;
row 'P read', { P.new(s()).v.join(',') }, '1,2', 2;
row 'bless', { E.bless(v => s()); 1 }, '1', 0;
row 'clone', { E.new.clone(v => s()); 1 }, '1', 0;
row 'clone read', { E.new.clone(v => s()).v.elems }, '2', 2;
row 'clone @', { E.new.clone(a => s()).a }, '[1 2]', 2;
row 'clone List', { E.new.clone(v => s().List).v.List }, '(1 2)', 2;
row 'Pair', { Pair.new('a', s()); 1 }, '1', 0;
row 'Pair read', { Pair.new('a', s()).value.elems }, '2', 2;
row 'Pair named', { Pair.new(:key<a>, :value(s())); 1 }, '1', 0;
row 'h.push', { my %h; %h.push('a' => s()); 1 }, '1', 0;
row 'h.push read', { my %h; %h.push('a' => s()); %h<a>.elems }, '2', 2;
row 'h.push h2', { my %h = a => 1; %h.push('a' => s()); %h }, '{a => [1 (1 2)]}', 2;
row 'h.append', { my %h; %h.append('a' => s()); %h }, '{a => (1 2)}', 2;
row 'Seq typed', { SQ.new(v => s()); 1 }, '1', 0;
row 'Pos typed', { PO.new(v => s().List); 1 }, '1', 0;
row 'Iter typed', { IT.new(v => s()); 1 }, '1', 0;
row 'rw', { my $o = RW.new(v => s()); $o.v.elems }, '2', 2;
row 'required', { RQ.new(v => s()); 1 }, '1', 0;
row 'sub', { C.new(v => s(), c => s()); 1 }, '1', 0;
row 'role', { RC.new(r => s()); 1 }, '1', 0;
row 'role pun', { R.new(r => s()); 1 }, '1', 0;
row 'twice', { my $e = E.new(v => s()); $e.v.elems + $e.v.elems }, '4', 2;
row 'twice List', { my $e = E.new(v => s().List); $e.v.elems + $e.v.sum }, '5', 2;
row 'for', { my $e = E.new(v => s()); my $c = 0; for $e.v { $c++ }; $c }, '2', 2;
row 'for flat', { my $e = E.new(v => s()); my $c = 0; for $e.v<> { $c++ }; $c }, '2', 2;
row 'say v', { ~E.new(v => s()).v }, '1 2', 2;
row 'idx', { E.new(v => s().List).v[1] }, '2', 2;
row 'idx seq', { E.new(v => s()).v[1] }, '2', 2;
row 'eqv', { E.new(v => s().List) eqv E.new(v => (1,2)) }, 'True', 2;
row 'is-deeply', { my $e = E.new(v => s().List); $e.v eqv (1,2) }, 'True', 2;
row 'bool', { ?E.new(v => s()).v }, 'True', 1;
row 'infinite', { E.new(v => (1..*).map({ $n++; $_ })).v[^3] }, '(1 2 3)', 3;
row 'gather', { E.new(v => gather { $n++; take 1 }); 1 }, '1', 0;
row 'gather read', { E.new(v => gather { $n++; take 1 }).v.elems }, '1', 1;
row 'gather @', { E.new(a => gather { $n++; take 1 }).a }, '[1]', 1;
row 'lines', { E.new(v => "a\nb".lines).v.elems }, '2', 0;
row 'method on v', { my $e = E.new(v => s()); $e.v.map(* + 1).List }, '(2 3)', 2;
row 'hash v', { my $e = E.new(v => s()); my %h = x => $e.v; %h<x>.elems }, '2', 2;
row 'Any.new', { Any.new(v => s()); 1 }, '1', 0;
row 'push', { my @x; @x.push(s()); 1 }, '1', 0;
row 'Array.new', { Array.new(s()).elems }, '2', 2;
row 'Set.new', { Set.new(s()).elems }, '2', 2;
row 'pair lit', { my $p = (a => s()); 1 }, '1', 0;
row 'slip', { E.new(|(v => s())); 1 }, '1', 0;
row 'slip h', { my %h = v => s(); E.new(|%h); 1 }, '1', 0;

role WithArray { has $.r; has @.a; has %.h }
row 'role pun, an @ attribute', { WithArray.new(a => s(), r => s()).a }, '[1 2]', 2;
role Generic[::X] { has $.r; has X @.a }
row 'parametric role pun', { Generic[Int].new(a => s(), r => s()).a }, '[1 2]', 2;
class Forward is E { method new(|c) { nextwith(|c) } }
row 'nextwith to the default constructor', { Forward.new(v => s(), a => s()).a }, '[1 2]', 2;

is (1...*) ~~ Positional, False, 'an infinite `...` sequence is a Seq, not Positional';
is (1...*).List ~~ Positional, True, '... and its List is Positional';
is (1...*) ~~ PositionalBindFailover, True, '... and it binds to an `@` parameter';
is ((1..*).map(* + 1)) ~~ Positional, False, 'nor is a `.map` over an infinite range';
