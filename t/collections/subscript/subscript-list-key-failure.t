use Test;

# A key subscript of a List or Array (`$l<n>`, `@a<n>`) is a Failure from
# `Any.AT-KEY` naming the real type, which throws only when sunk; it does not
# die where it is read, and it does not call every list an Array (#19892).
# Expected values are rakudo's.

plan 12;

my $l = (1, 2);
my @a = 1, 2;
my Int @t = 1;
class MyA is Array { }
my $sub = MyA.new(1, 2);

ok $l<n> ~~ Failure, 'a List key subscript is a Failure';
is $l<n>.exception.message, 'Type List does not support associative indexing.',
    '... naming List';
is @a<n>.exception.message, 'Type Array does not support associative indexing.',
    'an Array key subscript names Array';
is @t<n>.exception.message, 'Type Array[Int] does not support associative indexing.',
    'a typed Array is named with its type';
is $sub<n>.exception.message, 'Type MyA does not support associative indexing.',
    'an Array subclass is named by its class';
is @a<0>.exception.message, 'Type Array does not support associative indexing.',
    'an allomorph key is still associative';
is $l{"n"}.exception.message, 'Type List does not support associative indexing.',
    'the {} form too';
is (1, 2)<x>.^name, 'Failure', 'a literal List';

my $r = @a<n>;
nok $r.handled, 'the Failure is unhandled until looked at';
throws-like { @a<n>.sink }, Exception,
    message => 'Type Array does not support associative indexing.',
    'sinking it throws';
nok @a<n>:exists, ':exists is False';
lives-ok { my $x = $l<n>; 1 }, 'reading it does not die';
