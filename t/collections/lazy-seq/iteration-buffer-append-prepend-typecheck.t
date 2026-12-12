use Test;

# `IterationBuffer.append` and `.prepend` take an `IterationBuffer:D $buffer`:
# any other argument fails the binding type check (#20711).

plan 7;

my $b = IterationBuffer.new;
throws-like { $b.append([3, 4]) }, X::TypeCheck::Binding::Parameter,
    message => /'parameter ' \'\$buffer\' .* 'expected IterationBuffer but got Array'/,
    'append refuses an Array';
throws-like { $b.prepend((1,)) }, X::TypeCheck::Binding::Parameter,
    message => /'expected IterationBuffer but got List'/,
    'prepend refuses a List';
throws-like { $b.append(42) }, X::TypeCheck::Binding::Parameter,
    'append refuses an Int';
is $b.elems, 0, 'a refused argument adds nothing';

my $c = IterationBuffer.new;
$c.push(1);
$c.push(2);
$b.append($c);
is $b.List, (1, 2), 'append takes an IterationBuffer';
$b.prepend($c);
is $b.List, (1, 2, 1, 2), 'prepend takes an IterationBuffer';
ok $b.append($c) === $b, 'append answers the buffer';
