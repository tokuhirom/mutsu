use Test;

# Elements that `»++`, `++«`, `.first = v` and friends write are checked against
# the element type, and a closure does not make an array forget its type.

plan 19;

subset E of Int where * %% 2;

{
    my E @a = 2, 4;
    dies-ok { @a»++ }, '@a»++ checks the elements';
    is-deeply @a.List, (2, 4), '... and stores none of them';
}
{
    my E @a = 2, 4; my $r = @a;
    dies-ok { $r»++ }, '... through a scalar';
    dies-ok { ++«@a }, '++«@a checks them too';
    is-deeply @a.List, (2, 4), '... and stores none of them';
}
{
    my E %a = a => 2;
    dies-ok { %a»++ }, '%a»++ checks the values';
    is %a<a>, 2, '... and stores none of them';
}
{
    my Int @a = 1, 2;
    is-deeply (@a»++).List, (1, 2), 'values of the right type go in';
    is-deeply @a.List, (2, 3), '... and the old ones are the answer';
}
{
    my int @a = 1, 2, 3;
    dies-ok { @a.first = 2.5 }, '.first of an int array refuses a Rat';
    dies-ok { @a.head = Nil }, '.head refuses Nil';
    is @a.join(','), '1,2,3', '... and the array is as it was';
}
{
    my uint8 @a = 1, 2, 3;
    @a.tail = 300;
    is @a[2], 44, '.tail of a uint8 array wraps the value';
}
{
    my Int @a is default(7) = 1, 2, 3;
    my $c = { @a[1] = Nil };
    $c();
    is-deeply @a.of, Int, 'a captured array with a default keeps its type';
    is @a.join(','), '1,7,3', '... and its default';
    my $push = { @a.push('x') };
    dies-ok { $push() }, '... which .push checks';
}
{
    my Int %a is default(7) = a => 1;
    my $c = { %a<b> = 'x' };
    dies-ok { $c() }, 'a captured hash with a default checks a store';
}
{
    sub counter { my Int @a is default(7) = 1; -> { @a } }
    my $x = counter; my $y = counter;
    $x().push(2);
    is $x().raku, 'Array[Int].new(1, 2)', 'each call has a typed array of its own';
    is $y().raku, 'Array[Int].new(1)', '... which the other does not write';
}
