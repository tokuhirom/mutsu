use Test;

# Methods given code objects, on enough calls for each lane a warm method can
# take: the parameter is what the call was given, never a routine of its name.

plan 25;

sub f($x) { "outer f $x" }
sub by-two($x) { $x * 2 }

class Any-Callable does Callable { method CALL-ME($x) { "called $x" } }

class C {
    has $.n = 10;
    method pos($x, &f)          { f($x) }
    method only(&f)             { f($!n) }
    method scalar($x, $f)       { $f($x) }
    method typed($x, Callable $f) { $f($x) }
    method code($x, Code $f)    { $f($x) }
    method block($x, Block $f)  { $f.^name }
    method named($x, :&f)       { &f ?? f($x) !! 'none' }
    method opt($x, &f?)         { &f ?? f($x) !! 'none' }
    method pass($x, &f)         { self.pos($x, &f) }
    method inner($x, &f)        { (^3).map({ f($_ + $x) }).join(',') }
    method keep(&f)             { my &g = -> $x { f($x) }; &g }
    method name(&f)             { &f.name }
    method sig(&f:(Int))        { 'int' }
    method ro(&f)               { &f = { 1 }; 1 }
    multi method mm(&f)         { 'code' }
    multi method mm($x)         { 'other' }
    multi method kind(Block $b) { 'block' }
    multi method kind(Sub $s)   { 'sub' }
}

my $o = C.new;
sub warm(&body) { my $last; $last = body($_) for ^60; $last }

is warm({ $o.pos($_, { $_ + 1 }) }), 60, 'a block';
is warm({ $o.pos($_, &by-two) }), 118, 'a sub';
is warm({ $o.pos($_, * - 1) }), 58, 'a WhateverCode';
is warm(-> $i { $o.pos($i, $i %% 2 ?? &by-two !! { "odd $_" }) }), 'odd 59', 'one call site, two kinds';
is $o.pos(4, &by-two), 8, 'and again';
is warm({ $o.only({ $_ + 1 }) }), 11, 'only a block';
is warm({ $o.scalar($_, { $_ + 1 }) }), 60, 'a scalar parameter';
is warm({ $o.typed($_, { $_ + 1 }) }), 60, 'a Callable one';
is warm({ $o.code($_, &by-two) }), 118, 'a Code one';
is warm({ $o.block($_, { 1 }) }), 'Block', 'a Block one';
is $o.block(1, &by-two), 'Sub', 'and a Sub, which is one';
is warm({ $o.named($_, f => { $_ + 1 }) }), 60, 'a named one';
is warm({ $o.named($_) }), 'none', 'left out';
is warm({ $o.opt($_, { $_ + 1 }) }), 60, 'an optional one';
is warm({ $o.opt($_) }), 'none', 'left out';
is warm({ $o.pass($_, { $_ + 1 }) }), 60, 'passed on';
is warm({ $o.inner($_, * * 2) }), '118,120,122', 'called from a block';
is warm(-> $i { my $k = $i; $o.keep({ $_ + $k })(1) }), 60, 'kept in a closure';
is warm({ $o.name(&by-two) }), 'by-two', 'its name';
is warm({ $o.pos($_, Any-Callable.new) }), 'called 59', 'an object that does Callable';
dies-ok { $o.pos(1, 5) }, 'a value that is no Callable';
dies-ok { $o.ro({ 2 }) }, 'the parameter is readonly';
dies-ok { $o.sig(-> Str $x { 1 }) }, 'a signature is still checked';
is (^60).map({ $o.mm($_ %% 2 ?? { 1 } !! 1) }).tail(2).join(' '), 'code other', 'multi candidates';
is (^60).map({ $o.kind($_ %% 2 ?? { 1 } !! &by-two) }).tail(2).join(' '), 'block sub', 'chosen by the kind of code';
