use Test;

plan 24;

# A closure whose body calls a code value with variables as arguments, or
# uses the `self` around it.

class Gen {
    has &.gen = -> $n, $a { $n * 10 + $a };
    has $.k = 4;
    has $.count = 0;
    method accessor() { my $n = 1; my $dim = 2; my &c = -> $m { self.gen.($n + $m, $dim) }; c(1) ~ ' ' ~ c(2) }
    method topic()    { my $n = 1; my &c = { self.gen.($n, $_) }; c(1) ~ ' ' ~ c(2) }
    method private()  { my $dim = 2; my &c = -> $m { &!gen($m, $dim) }; c(1) ~ ' ' ~ c(2) }
    method mapped()   { my $n = 1; (^3).map({ self.gen.($n, $_) }).join(' ') }
    method kay()      { my &c = -> $x { self.k + $x }; c(1) + c(2) }
    method bump()     { my &c = -> $x { $!count += $x; self.count }; c(1); c(2) }
    method me()       { my &c = -> $x { self }; c(1) === self }
    method other($o)  { my &c = -> $x { self.k ~ $o.k }; c(1) }
    method !hidden($x) { $x + $!k }
    method hidden()   { my &c = -> $x { self!hidden($x) }; c(1) }
    method closure()  { my &c = -> $x { self.k + $x }; &c }
}
my $g = Gen.new;
is $g.accessor, '22 32', 'the value of an accessor of `self`';
is $g.topic, '11 12', '... with the topic as an argument';
is $g.private, '12 22', 'a private code attribute';
is $g.mapped, '10 11 12', 'a block given to `.map`';
is $g.kay, 11, 'a method of `self`';
is $g.bump, 3, 'an attribute the body assigns';
ok $g.me, '`self` as the value';
is $g.other(Gen.new(k => 9)), '49', 'another object of the class';
is $g.hidden, 5, 'a private method';
is Gen.new(k => 7).closure.(1), 8, 'the closure outlives the method';
class Caller { has $.k = 100; method run(&c) { c(1) } }
is Caller.new.run(Gen.new(k => 7).closure), 8, '... and is called from another object';

sub inc($x is rw) { $x++ }
my &add = -> $a, $b is rw { $b += $a };
my $total = 1;
my &through = -> $n { &add.($n, $total) };
through(2); through(3);
is $total, 6, 'an `is rw` parameter binds a captured variable';

my &inc-topic = { &inc.($_) };
my $v = 1;
inc-topic($v);
is $v, 2, '... and the topic';

my &raw = -> $a is raw { $a.VAR.^name };
my $s = 1;
my &names = -> $n { &raw.($s) };
is names(1), 'Scalar', 'an `is raw` parameter gets the container';

my &two = -> $f, $x { $f.($x, $x) };
is two(-> $a, $b { $a + $b }, 4), 8, 'a parameter is called with a parameter';
is two(* * *, 5), 25, '... a WhateverCode';
sub plus($a, $b) { $a + $b + 100 }
is two(&plus, 1), 102, '... a routine';

my &named = -> $f, $x { $f.($x, by => $x) };
is named(-> $a, :$by { $a * $by }, 3), 9, 'a named argument';

my @list = 1, 2, 3;
my %opt = a => 1;
my &agg = -> $f { $f.(@list, %opt) };
is agg(-> @l, %h { @l.sum + %h<a> }), 7, 'captured aggregates as arguments';
agg(-> @l, %h { @l.push(4); %h<b> = 2 });
is @list.elems ~ %opt.elems, '42', '... which the callee fills';

my &fails = -> $f, $x { $f.($x) };
throws-like { fails(-> Int $a { $a }, 'x') }, X::TypeCheck::Binding::Parameter, 'a binding error';
is two(-> $a, $b { $a - $b }, 4), 0, '... and later calls work';

my &copy = -> $f, $x { $f.($x); $x };
dies-ok { copy(-> $a is rw { $a = 5 }, 1) }, 'a parameter is not writable';
my $n = 10;
my &shadow = -> $f { my $n = 1; $f.($n); $n };
is shadow(-> $a is rw { $a++ }), 2, 'a variable of the body as an `is rw` argument';
