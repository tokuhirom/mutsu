use Test;

# A native-typed array attribute is an `array[T]` whether or not it has an
# initializer, and a native integer element is stored wrapped to its width
# (#21394).

plan 8;

class C { has int @.a = 1, 2; method w { @!a.WHAT } }
is C.new.w.raku, 'array[int]', 'has int @.a = ... is an array[int]';
is C.new.a.of.raku, 'int', 'its .of is int';

class S { has str @.s = <a b> }
is S.new.s.WHAT.raku, 'array[str]', 'has str @.s = ... is an array[str]';

class N { has num @.n = 1e0 }
is N.new.n.WHAT.raku, 'array[num]', 'has num @.n = ... is an array[num]';

class B { has uint8 @.b }
is-deeply B.new(b => (255, 256)).b.List, (255, 0), 'a uint8 element wraps';
is B.new.b.WHAT.raku, 'array[uint8]', 'an uninitialized one is typed too';

my $c = C.new;
$c.a.push(3);
is $c.a.WHAT.raku, 'array[int]', 'it stays typed after a push';

class E { has Int @.a = 1, 2 }
is E.new.a.WHAT.raku, 'Array[Int]', 'a class element type is unchanged';
