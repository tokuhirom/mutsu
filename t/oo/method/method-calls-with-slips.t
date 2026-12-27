use Test;

# A method called with a slip, `$o.m(|@a)`. Each shape runs several times, so
# that the later calls find the method in the call caches.

plan 42;

sub thrice(&code) { (^3).map({ code() }).join(' ') }

class C {
    has $.n = 0;
    method one($a) { "<$a>" }
    method two($a, $b) { "$a-$b" }
    method opt($a, $b = 'd') { "$a,$b" }
    method none() { 'none' }
    method named($a, :$k = 0) { "$a:$k" }
    method typed(Int $a) { $a + 1 }
    method bump($x is rw) { $x++; $x }
    method raw(\x) { x = x + 1; x }
    method copy($x is copy) { $x++; $x }
    method grows($x) { $x.push(0); $x.elems }
    method list(*@r) { @r.raku }
    method cap(|c) { c.elems ~ c[0] }
    method on(|c) { self.one(|c) }
    method rw-on(|c) { self.bump(|c) }
    method pair-type($p) { $p.^name }
    multi method mu(Int $a) { "int $a" }
    multi method mu(Str $a) { "str $a" }
    multi method mu($a, $b) { "two $a$b" }
    method !hidden($a) { "h$a" }
    method shows(|c) { self!hidden(|c) }
    method new-n(|c) { self.new(|c).n }
}
class D is C { method one($a) { 'D' ~ callsame } }
my $o = C.new;
my @one = 5,;
my @two = 1, 2;
my @empty;
is thrice({ $o.one(|@one) }), '<5> <5> <5>', 'one item';
is thrice({ $o.two(|@two) }), '1-2 1-2 1-2', 'two items';
is thrice({ $o.two(1, |@one) }), '1-5 1-5 1-5', 'after an argument';
is thrice({ $o.two(|@one, |@one) }), '5-5 5-5 5-5', 'two slips';
is thrice({ $o.opt(|@one) }), '5,d 5,d 5,d', 'a default fills in';
is thrice({ $o.none(|@empty) }), 'none none none', 'nothing';
is thrice({ C.new.one(|@one) }), '<5> <5> <5>', 'on an object just made';
is thrice({ C.one(|@one) }), '<5> <5> <5>', 'on a type object';
is thrice({ D.new.one(|@one) }), 'D<5> D<5> D<5>', 'callsame';
is (@one, @two, @one).map(-> @a { $o.opt(|@a) }).join(' '), '5,d 1,2 5,d', 'other counts at one site';
is ((1,), ('x',), (2, 3), (4,)).map(-> @a { $o.mu(|@a) }).join(' '),
    'int 1 str x two 23 int 4', 'a multi at one site';
dies-ok { $o.two(|@one) }, 'too few';
dies-ok { $o.one(|@two) }, 'too many';
is $o.two(|@two), '1-2', '... and right again';
is thrice({ $o.typed(|@one) }), '6 6 6', 'a typed parameter';
throws-like { $o.typed(|('x',)) }, X::TypeCheck::Binding::Parameter, 'of another type';

my %h = k => 3;
is thrice({ $o.named(|@one) }), '5:0 5:0 5:0', 'a named parameter left out';
is thrice({ $o.named(|@one, |%h) }), '5:3 5:3 5:3', 'a slipped hash';
is thrice({ $o.named(|@one, k => 4) }), '5:4 5:4 5:4', 'a named argument';
is thrice({ $o.named(|\(5, :k(6))) }), '5:6 5:6 5:6', 'a capture with one';
is $o.named(|@one), '5:0', '... and without again';
my @pairs = (a => 1),;
is thrice({ $o.pair-type(|@pairs) }), 'Pair Pair Pair', 'a Pair element stays positional';

my @cells = 1,;
is thrice({ $o.bump(|@cells) }), '2 3 4', 'is rw';
is @cells[0], 4, '... reaches the element';
is thrice({ $o.raw(|@cells) }), '5 6 7', 'a sigilless parameter';
is @cells[0], 7, '... too';
is thrice({ $o.copy(|@cells) }), '8 8 8', 'is copy';
is @cells[0], 7, '... leaves it alone';
my @nested = [1, 2],;
is thrice({ $o.grows(|@nested) }), '3 4 5', 'an array element is the same array';
is @nested[0].elems, 5, '... for the caller';
is thrice({ $o.list(|@two) }), '[1, 2] [1, 2] [1, 2]', 'a slurpy';
is thrice({ $o.cap(|@two) }), '21 21 21', 'a capture parameter';

is thrice({ $o.on(5) }), '<5> <5> <5>', 'a method that passes its arguments on';
my $n = 1;
is thrice({ $o.on($n) }), '<1> <1> <1>', '... a variable';
is thrice({ $o.rw-on($n) }), '2 3 4', '... to is rw';
is $n, 4, '... and writes it';
is thrice({ $o.shows(1) }), 'h1 h1 h1', '... to a private method';
is thrice({ $o.new-n(n => 7) }), '7 7 7', '... to new';
is (^3).map({ $o.typed(|(any(1, 2),)).^name }).join(' '), 'Junction Junction Junction', 'a junction threads';
is thrice({ $o.one(|(1 .. 1)) }), '<1> <1> <1>', 'a range';
is thrice({ $o.two(|(1, 2).map(* + 1)) }), '2-3 2-3 2-3', 'a Seq';
is thrice({ my $m = 'one'; $o."$m"(|@one) }), '<5> <5> <5>', 'by a name in a variable';
