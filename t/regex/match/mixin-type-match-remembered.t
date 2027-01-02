use Test;
use NativeCall;

# `$x ~~ C[T]` for a class with a role mixed in is answered from memory after
# the first time. Ask each pair several times, in turns.

plan 15;

my $num = CArray[num64].new(1e0, 2e0);
my $int = CArray[int32].new(1, 2);

sub answers(&ask) { (^3).map({ ask().Str }).unique.join(' ') }

sub num-array($v) { $v ~~ CArray[num64] }
sub int-array($v) { $v ~~ CArray[int32] }
sub any-array($v) { $v ~~ CArray }
sub not-num-array($v) { $v !~~ CArray[num64] }

is answers({ ($num, $int, CArray[num64], CArray[int32], CArray).map(&num-array) }),
    'True False True False False', 'against CArray[num64]';
is answers({ ($num, $int, CArray[num64], CArray[int32], CArray).map(&int-array) }),
    'False True False True False', 'against CArray[int32]';
is answers({ ($num, $int, CArray[num64], CArray[int32], CArray).map(&any-array) }),
    'True True True True True', 'against CArray';
is answers({ ($num, $int, CArray[num64], CArray[int32]).map(&not-num-array) }),
    'False True False True', 'negated';
is answers({ ([1e0], (1e0,), 1e0, 'x', Num, Any, {}, Nil).map(&num-array) }),
    'False False False False False False False False', 'other values';

role Tag[::T] { method tag { T.^name } }
role Loose[$n] { }
class Box { has $.n }
class Sub-Box is Box { }
class Other { }
subset Small of Int where * < 10;

my \Int-Box = Box but Tag[Int];
my \Str-Box = Box but Tag[Str];
my \Small-Box = Box but Tag[Small];
my \Five-Box = Box but Loose[5];
sub boxes($v) { ($v ~~ Int-Box, $v ~~ Str-Box, $v ~~ Small-Box, $v ~~ Five-Box, $v ~~ Box) }

is answers({ boxes(Box.new) }), 'False False False False True', 'a plain object';
is answers({ boxes(Sub-Box.new) }), 'False False False False True', 'an object of a subclass';
is answers({ boxes(Box.new but Tag[Int]) }), 'True False False False True', 'an object with the role';
is answers({ boxes(Box.new but Tag[Str]) }), 'False True False False True', 'an object with the role of another type';
is answers({ boxes(Int-Box.new) }), 'True False False False True', 'an object of the type';
is answers({ boxes(Int-Box) }), 'True False False False True', 'the type itself';
is answers({ boxes(Other.new) }), 'False False False False False', 'an unrelated object';

# A user ACCEPTS in the role itself.
role Takes-All { method ACCEPTS($) { True } }
my \Open = Box but Takes-All;
is answers({ 5 ~~ Open }), 'True', 'a role with ACCEPTS';

# The same in closures, which take the type's name along.
my &in-a-block = -> $v { ($v ~~ CArray[num64], $v ~~ CArray[int32], $v ~~ CArray) };
is answers({ ($num, $int, CArray[num64], 5).map(&in-a-block).flat }),
    'True False True False True True True False True False False False', 'in a block';
my $held = $int;
my &on-a-captured = { $held ~~ CArray[num64] };
is answers({ my @got = on-a-captured(); $held = $num; @got.push: on-a-captured(); $held = 5; @got.push: on-a-captured(); $held = $int; @got }),
    'False True False', 'a captured variable';
