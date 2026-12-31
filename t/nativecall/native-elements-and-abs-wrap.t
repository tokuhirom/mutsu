use Test;

# Native array elements, sigilless names of native variables and `abs` are
# native operands beside each other, and an `Int` beside a literal (#25891).

plan 40;

my int $low = -9223372036854775807;
$low--;
my int $high = 9223372036854775807;
my int @a = $low, 5;
my int @s[2;2];
@s[0;0] = $low;
my \alias = $low;
my $i = 0;

is -@a[0], $low, '- of an element';
is -(@a[0]), $low, '... in parentheses';
is -@a[$i], $low, '... with a variable subscript';
is -@s[0;0], $low, '- of a shaped element';
is -alias, $low, '- of a sigilless name';
is prefix:<->($low), $low, '- called by name';

is @a[0] + @a[0], 0, 'element + element';
is @a[0] * @a[1], $low, 'element * element';
is @a[0] + $low, 0, 'element + variable';
is $high + @a[1], -9223372036854775804, 'variable + element';
is @s[0;0] - $high, 1, 'shaped element - variable';
is alias + alias, 0, 'sigilless + sigilless';
is alias + $low, 0, 'sigilless + variable';
is infix:<+>(@a[0], @a[0]), 0, 'called by name';
is $low * 1 + @a[0], 0, 'an answer + element';

is @a[0] - 1, -9223372036854775809, 'element - literal';
is alias - 1, -9223372036854775809, 'sigilless - literal';
is @a[0] + @a[0] + @a[0], $low, 'a chain';
is $high * @a[0] * 2, -18446744073709551616, 'the answer is an Int beside a literal';
is @a[0] + -$low, -18446744073709551616, 'element + negation';
is -@a[0] + 1, -9223372036854775807, 'the negation of an element';
is -@a[0] + $low, -18446744073709551616, '... beside a variable';

is abs($low), $low, 'abs';
is (abs $low), $low, 'abs as a list operator';
is abs(@a[0]), $low, 'abs of an element';
is abs(alias), $low, 'abs of a sigilless name';
is abs(-$low), $low, 'abs of a negation';
is abs($low) + $low, 0, 'abs beside a variable';
is abs($low) - 1, -9223372036854775809, '... and a literal';
is abs(-5), 5, 'abs of a literal';
is $low.abs, 9223372036854775808, 'the method answers an Int';
{
    my Int $boxed = $low;
    is abs($boxed), 9223372036854775808, 'abs of an Int';
    is -$boxed, 9223372036854775808, '- of an Int';
}
{
    my sub abs($x) { 'own' }
    is abs($low), 'own', 'a sub abs';
}

{
    my int @b = $low, 5;
    @b[0] += @b[0];
    is @b[0], 0, 'element += element';
    @b[0] = $low;
    @b[0] -= @b[1];
    is @b[0], 9223372036854775803, 'element -= element';
    my int $sum = $low;
    $sum += @a[0];
    is $sum, 0, 'variable += element';
}

sub twice(int @x) { @x[0] + @x[0] }
is twice(@a), 0, 'elements of a parameter';
class C {
    has int $.x;
    has int @.y;
    method size { abs($!x) }
    method negated { -@!y[0] }
}
is C.new(x => $low).size, $low, 'abs of an attribute';
is C.new(y => $low).negated, $low, '- of an element of an attribute';
