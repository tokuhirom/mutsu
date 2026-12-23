use Test;

# A chained store checks the value against the element type of the container it
# lands in (#23276).

sub refuses(&code, Str $expected, Str $what) {
    my $message = '';
    { code(); CATCH { default { $message = .message } } }
    is $message, $expected, $what;
}

my constant IN-ELEMENT = 'Type check failed in assignment; expected Int but got Str ("x")';

my Array[Int] @a;
@a[1][0] = 1;
refuses { @a[1][0] = 'x' }, IN-ELEMENT, 'two levels';
is @a.raku, 'Array[Array[Int]].new(Array[Int], Array[Int].new(1))', 'the old value stays';

my %h = a => Array[Int].new(1);
refuses { %h<a>[0] = 'x' }, IN-ELEMENT, 'a typed array in an untyped hash';

my %g = a => {b => Array[Int].new(1)};
refuses { %g<a><b>[0] = 'x' }, IN-ELEMENT, 'three levels';
is-deeply %g<a><b>[0], 1, 'the old value stays there, too';

subset Positive of Int where * > 0;
my Array[Positive] @p;
dies-ok { @p[0][1] = -4 }, 'a subset element type';
@p[0][1] = 4;
is @p[0][1], 4, 'which takes a value of its own';

my Array[Int] %e;
%e<a>[0] = 1;
%e<a>[1] = 2;
is %e.raku, '(my Array[Int] % = :a(Array[Int].new(1, 2)))', 'an element type that is an array';

my Int %i;
refuses { %i<a><b> = 1 },
    q[Type check failed for an element of %i{'a'}; expected Int but got Hash ({})],
    'a hash in an Int element';
refuses { %i<a><b><c> = 1 },
    q[Type check failed for an element of %i{'a'}; expected Int but got Hash ({})],
    'and with one more level';
my Str @s;
dies-ok { @s[1]<b><c> = 1 }, 'in an array, too';

@a[1][0] = Nil;
is-deeply @a[1][0], Int, 'Nil resets the element to its type';

done-testing;
