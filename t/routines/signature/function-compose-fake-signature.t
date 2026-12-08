use Test;

plan 16;

sub add-one($x) { $x + 1 }
sub double($x) { $x * 2 }
my $ordinary = &add-one o &double;
is $ordinary.WHAT.gist, '(Block+{FakeSignature[Int,Int,Mu]})',
    'composing ordinary callables produces a Block with FakeSignature';
is $ordinary.signature.gist, '(|args)', 'the composed callable exposes a capture signature';
is $ordinary.arity, 1, 'its arity still comes from the right operand';
is $ordinary.count, 1, 'its count still comes from the right operand';
is $ordinary(4), 9, 'it still composes the calls';

my $whatever = (* - 1) o (* * 2);
is $whatever.WHAT.gist, '(Block+{FakeSignature[Int,Int,Mu]})',
    'the same result type applies to WhateverCode operands';
is $whatever.signature.gist, '(|args)', 'WhateverCode composition exposes a capture signature';
is $whatever(4), 7, 'WhateverCode composition still calls both operands';

sub decorate(Str $s --> Str) { $s ~ '!' }
sub stringify(Int $n --> Str) { $n.Str }
my $typed = &decorate o &stringify;
is $typed.WHAT.gist, '(Block+{FakeSignature[Int,Int,Str]})',
    'the FakeSignature mixin retains the left result type';
is $typed.signature.gist, '(|args)', 'the exposed signature stays a capture';
is $typed.signature.returns, Mu, 'the exposed signature has the capture return type';
is $typed.of, Str, 'the composed callable retains the left return type for .of';
is $typed(4), '4!', 'typed composition remains callable';

my $nested = &add-one o &double o &add-one;
is $nested.WHAT.gist, '(Block+{FakeSignature[Int,Int,Mu]})',
    'nested composition keeps the Block and FakeSignature type';
is $nested.signature.gist, '(|args)', 'nested composition keeps the capture signature';
is $nested(4), 11, 'nested composition still calls every operand';
