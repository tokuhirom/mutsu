use Test;

# A named routine called with a slip: `f(|@a)`. Each shape runs several times,
# so that the later calls find the routine in the call caches.

plan 45;

sub thrice(&code) { (^3).map({ code() }).join(' ') }

sub one($a) { "<$a>" }
sub two($a, $b) { "$a-$b" }
sub opt($a, $b = 'd', $c?) { "$a,$b,{$c // 'u'}" }
sub none() { 'none' }
my @one = 5,;
my @two = 1, 2;
my @empty;
is thrice({ one(|@one) }), '<5> <5> <5>', 'one item';
is thrice({ two(|@two) }), '1-2 1-2 1-2', 'two items';
is thrice({ two(1, |@one) }), '1-5 1-5 1-5', 'after an argument';
is thrice({ two(|@one, 1) }), '5-1 5-1 5-1', 'before an argument';
is thrice({ two(|@one, |@one) }), '5-5 5-5 5-5', 'two slips';
is thrice({ opt(|@one) }), '5,d,u 5,d,u 5,d,u', 'defaults fill in';
is thrice({ opt(|@two, 3) }), '1,2,3 1,2,3 1,2,3', 'all of them';
is thrice({ none(|@empty) }), 'none none none', 'nothing into no parameter';
is thrice({ one(|(4,)) }), '<4> <4> <4>', 'a list';
is thrice({ two(|(1 .. 2)) }), '1-2 1-2 1-2', 'a range';
is thrice({ two(|(1, 2).map(* + 1)) }), '2-3 2-3 2-3', 'a Seq';
is thrice({ one(|7) }), '<7> <7> <7>', 'a value';
for ^3 { two(|@two) }
dies-ok { two(|@one) }, 'too few';
dies-ok { none(|@one) }, 'one for no parameter';
dies-ok { one(|@two) }, 'too many';
is two(|@two), '1-2', '... and right again';

sub typed(Int $a) { $a + 1 }
is thrice({ typed(|@one) }), '6 6 6', 'a typed parameter';
my @str = 'x',;
throws-like { typed(|@str) }, X::TypeCheck::Binding::Parameter, 'of another type';

sub named($a, :$k = 0) { "$a:$k" }
my %h = k => 3;
is thrice({ named(|@one) }), '5:0 5:0 5:0', 'a named parameter left out';
is thrice({ named(|@one, |%h) }), '5:3 5:3 5:3', 'a slipped hash';
is thrice({ named(|@one, k => 4) }), '5:4 5:4 5:4', 'a named argument';
is thrice({ named(|\(5, :k(6))) }), '5:6 5:6 5:6', 'a capture with one';
sub pair($p) { $p.^name }
my @pairs = (a => 1),;
is thrice({ pair(|@pairs) }), 'Pair Pair Pair', 'a Pair element stays positional';

sub bump($x is rw) { $x++; $x }
my @cells = 1,;
is thrice({ bump(|@cells) }), '2 3 4', 'is rw';
is @cells[0], 4, '... reaches the element';
sub raw(\x) { x = x + 1; x }
is thrice({ raw(|@cells) }), '5 6 7', 'a sigilless parameter';
is @cells[0], 7, '... too';
sub copy($x is copy) { $x++; $x }
is thrice({ copy(|@cells) }), '8 8 8', 'is copy';
is @cells[0], 7, '... leaves it alone';
sub refuses($x) { try { $x = 9 }; $x }
is thrice({ refuses(|@cells) }), '7 7 7', 'a readonly parameter';
is @cells[0], 7, '... does as well';

my @nested = [1, 2],;
sub grows($x) { $x.push(0); $x.elems }
is thrice({ grows(|@nested) }), '3 4 5', 'an array element is the same array';
is @nested[0].elems, 5, '... for the caller';
sub elems-of(@x) { @x.elems }
is thrice({ elems-of(|@nested) }), '5 5 5', 'into an @ parameter';

sub list(*@r) { @r.raku }
is thrice({ list(|@two) }), '[1, 2] [1, 2] [1, 2]', 'a slurpy';
sub lol(**@r) { @r.elems }
is thrice({ lol(|@nested, |@two) }), '3 3 3', 'a ** slurpy';
sub cap(|c) { c.elems ~ c[0] }
is thrice({ cap(|@two) }), '21 21 21', 'a capture parameter';
sub twice(|c) { bump(|c) }
my $n = 1;
is thrice({ twice($n) }), '2 3 4', 'through a capture';
is $n, 4, '... to the variable';
sub plainly(|c) { one(|c) }
is thrice({ plainly($n) }), '<4> <4> <4>', '... and by value';
sub keeps(|c) { my $s = holds(|c); $n = 50; $s() }
sub holds($v) { -> { $v } }
$n = 4;
is keeps($n), 4, 'a parameter keeps the value of the call';

sub any-of(Int $x) { $x * 2 }
my @junction = any(1, 2),;
is (^3).map({ any-of(|@junction).^name }).join(' '), 'Junction Junction Junction', 'a junction threads';
my @undef = Any,;
sub defined-too($x) { $x.defined }
is thrice({ defined-too(|@undef) }), 'False False False', 'an undefined item';

sub first(|c) { 'plain' }
is first(|@one), 'plain', 'before the wrap';
&first.wrap(-> |c { 'wrapped ' ~ callsame });
is first(|@one), 'wrapped plain', 'a wrapped routine';
