use Test;

plan 42;

# An omitted parameter whose default is a method call on the invocant.
my @log;
my $limit = 5;
class C {
    has $.n is rw = 1;
    has $!cell = 10;
    method kind { @log.push: 'kind'; 'k' ~ $!n }
    method cell is raw { $!cell }
    method proxy is raw { Proxy.new(FETCH => -> $ { $!cell }, STORE => -> $, $v { $!cell = $v }) }
    method bad { die 'no default' }
    method nil { Nil }
    method list { 1, 2, 3 }
    method early { return 'early'; 'late' }
    method warns { warn 'careful'; 'warned' }
    method dyn { $*d // 'undefined' }
    method topic { $_ }
    method caller-sub { callframe(1).code.name }
    method again { self.simple }

    method simple(:$t = self.kind) { $t }
    method twigil(:$t = $.kind) { $t }
    method raw(:$t is raw = self.kind) { $t }
    method two($p, $q = self.kind, :$t = self.kind) { "$p $q $t" }
    method set-cell(:$t is raw = self.cell) { $t = 20; $!cell }
    method set-proxy(:$t is raw = self.proxy) { $t = 30; $!cell }
    method read-proxy(:$t = self.proxy) { $!cell = 40; $t }
    method copy(:$t is copy = self.kind) { $t ~= '!'; $t }
    method typed(Int :$t = self.kind) { $t }
    method dies(:$t = self.bad) { $t }
    method nothing(:$t = self.nil) { $t.raku }
    method array(:@t = self.list) { @t.elems }
    method returns(:$t = self.early) { $t }
    method warned(:$t = self.warns) { $t }
    method dynamic(:$*d = self.dyn) { $*d }
    method topic-kept(:$t = self.kind) { $_ = 7; "$_ $t" }
    method depth($n, :$t = self.kind) { $n ?? self.depth($n - 1) ~ $t !! $t }
    method named(:$t = self.caller-sub) { $t }
}
class D is C { method kind { 'child' } }

my $c = C.new;
sub warm(&c) { my $r; $r = c() for ^5; $r }

is warm({ $c.simple }), 'k1', '`self.kind`';
is @log.elems, 5, 'it is called once for each call';
@log = ();
is warm({ $c.simple(t => 1) }), 1, 'the argument is given';
is @log.elems, 0, '... and the method is not called';
is warm({ $c.twigil }), 'k1', '`$.kind`';
is warm({ $c.raw }), 'k1', 'an `is raw` parameter';
is warm({ $c.two(0) }), '0 k1 k1', 'two defaults';
is warm({ $c.two(0, 1) }), '0 1 k1', 'one of them omitted';
is warm({ $c.set-cell }), 20, 'a raw parameter keeps the container the method gives';
is warm({ $c.set-proxy }), 30, 'and a Proxy';
is warm({ C.new.read-proxy }), 10, 'any other parameter fetches the Proxy';
is warm({ $c.copy }), 'k1!', '`is copy`';
throws-like { $c.typed }, X::TypeCheck, 'a value of the wrong type';
is warm({ (try $c.dies) // $!.message }), 'no default', 'a method that dies';
is $c.simple, 'k1', '... and the next call';
is warm({ $c.array }), 3, 'an array parameter';
is warm({ $c.returns }), 'early', '`return` in the method';
{
    my $warnings = 0;
    CONTROL { when CX::Warn { $warnings++; .resume } }
    is warm({ $c.warned }), 'warned', 'a warning in the method';
    is $warnings, 5, '... is seen by the caller';
}
is warm({ $c.dynamic }), 'undefined', 'a dynamic parameter is undefined in its own default';
$_ = 'mine';
is warm({ $c.topic-kept }), '7 k1', 'the topic of the method is its own';
is $_, 'mine', '... and not the caller\'s';
is $c.depth(20).chars, 42, 'in recursion';
is warm({ D.new.simple }), 'child', 'the method of a subclass';
$c.n = 2;
is $c.simple, 'k2', 'the invocant changed';
is ($c, D.new, $c).map(*.simple).join(' '), 'k2 child k2', 'invocants of two classes';
class W { method kind { 'plain' }; method simple(:$t = self.kind) { $t } }
my $h = W.^find_method('kind').wrap(-> \s { 'wrapped' });
is W.new.simple, 'wrapped', 'a wrapped method';
W.^find_method('kind').unwrap($h);
is W.new.simple, 'plain', '... and unwrapped';
is (^4).map({ start { warm({ $c.simple }) } }).map({ await $_ }).join(' '), 'k2 k2 k2 k2', 'on threads';
is warm({ $c.named }), warm({ $c.named }), 'the name of the calling routine does not change';

# A `Proxy` as the default of a raw parameter with a type.
my $held = 1;
my $fetches = 0;
sub proxy is raw { Proxy.new(FETCH => -> $ { $fetches++; $held }, STORE => -> $, $v { $held = $v }) }
sub raw-sub(:$t is raw = proxy()) { $t = 5; $held }
is raw-sub(), 5, 'a sub with a Proxy default';
is $fetches, 1, '... which is fetched once';
sub raw-typed(Int :$t is raw = proxy()) { $t = 6; $held }
is raw-typed(), 6, 'the value a Proxy gives has the type';
$held = 'text';
throws-like { raw-typed() }, X::TypeCheck, '... or has not';

# A raw parameter takes the container that the method hands out.
class A {
    has $.a is rw = 1;
    has $.b = 2;
    method over is raw { $!a }
    method accessor(:$t is raw = self.a) { $t = 10; $!a }
    method twigil(:$t is raw = $.a) { $t = 11; $!a }
    method method(:$t is raw = self.over, :$u is raw = self.a) { $t++; $u++; $!a }
    method read-only(:$t is raw = self.b) { $t = 3 }
    method plain-after(:$t is raw = self.a, :$v = self.a) { $t = 20; $v }
}
class B is A { has $.other = 5; method a is raw { $!other } }
my $o = A.new;
is warm({ $o.accessor }), 10, 'an `is rw` accessor gives the attribute';
is warm({ $o.twigil }), 11, '... and so does `$.a`';
is warm({ $o.method }), 21, 'two parameters share the container';
dies-ok { $o.read-only }, 'a read-only accessor gives a value';
is $o.b, 2, '... and the attribute stays';
$o.a = 1;
is $o.plain-after, 1, 'a value parameter after a raw one copies the value';
my $b = B.new;
is warm({ $b.accessor }), 1, 'a method that overrides the accessor';
is $b.other, 10, '... gives its own container';
