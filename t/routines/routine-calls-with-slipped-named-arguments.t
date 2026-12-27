use Test;

# A named routine called with a slip that holds named arguments, `f(1, |%h)`.
# Each shape runs several times, so that the later calls find the routine in
# the call caches.

plan 30;

sub thrice(&code) { (^3).map({ code() }).join(' ') }

my %h = k => 3;
my %two = k => 3, l => 4;
my %none;
sub one($a, :$k = 0) { "$a:$k" }
sub both($a, :$k, :$l = 'd') { "$a:{$k // 'u'}:$l" }
sub only-named(:$k = 0) { "k$k" }
sub need($a, :$k!) { "$a:$k" }
is thrice({ one(1, |%h) }), '1:3 1:3 1:3', 'a hash';
is thrice({ one(1, |%none) }), '1:0 1:0 1:0', 'an empty hash';
is thrice({ one(|%h, 1) }), '1:3 1:3 1:3', 'the hash first';
is thrice({ both(1, |%two) }), '1:3:4 1:3:4 1:3:4', 'two names';
is thrice({ both(1, |%h) }), '1:3:d 1:3:d 1:3:d', 'one of two';
is thrice({ only-named(|%h) }), 'k3 k3 k3', 'nothing else';
is thrice({ one(|(1,), |%h) }), '1:3 1:3 1:3', 'a list and a hash';
is thrice({ one(|\(1, :k(5))) }), '1:5 1:5 1:5', 'a capture';
is thrice({ one(1, |(:k(6))) }), '1:6 1:6 1:6', 'a pair';
is thrice({ one(|(1,)) }), '1:0 1:0 1:0', 'only positionals';
is thrice({ one(1, |%h, |{ k => 9 }) }), '1:9 1:9 1:9', 'the last of two wins';
is thrice({ need(1, |%h) }), '1:3 1:3 1:3', 'a required one';
dies-ok { need(1, |%none) }, '... missing';
dies-ok { one(1, |{ z => 1 }) }, 'an unknown name';
dies-ok { one(|%h) }, 'a missing positional';
is one(1, |%h), '1:3', '... and right again';
is (%h, %none, { k => 7 }).map(-> %o { one(1, |%o) }).join(' '), '1:3 1:0 1:7',
    'other names at one site';

sub typed(Int :$k = 0) { $k + 1 }
is thrice({ typed(|%h) }), '4 4 4', 'a typed one';
throws-like { typed(|{ k => 'x' }) }, X::TypeCheck::Binding::Parameter, 'of another type';
sub sets(:$k is copy) { $k++; $k }
is thrice({ sets(|%h) }), '4 4 4', 'is copy';
is %h<k>, 3, '... leaves the element alone';
sub bumps(:$k! is rw) { $k++; $k }
is thrice({ bumps(|%h) }), '4 5 6', 'is rw';
is %h<k>, 6, '... writes the element';
sub rest(*%o) { %o.sort.map({ .key ~ .value }).join }
is thrice({ rest(|%two) }), 'k3l4 k3l4 k3l4', 'a named slurpy';
my %list = k => [1, 2];
sub grows(:$k) { $k.push(0); $k.elems }
is thrice({ grows(|%list) }), '3 4 5', 'an array element is the same array';
sub aliased(:key(:$k) = 0) { "a$k" }
is thrice({ aliased(|%h) }), 'a6 a6 a6', 'by a second name';
sub on(|c) { one(|c) }
is thrice({ on(1, k => 2) }), '1:2 1:2 1:2', 'through a capture';
my &block = -> |c { one(|c) };
is thrice({ block(1, k => 2) }), '1:2 1:2 1:2', '... of a block';
sub pairs($p, :$k = 0) { $p.^name ~ $k }
my @p = (k => 1),;
is thrice({ pairs(|@p) }), 'Pair0 Pair0 Pair0', 'a Pair element stays positional';
is thrice({ one(any(1, 2).^name, |%h) }), 'Junction:6 Junction:6 Junction:6', 'beside another argument';
