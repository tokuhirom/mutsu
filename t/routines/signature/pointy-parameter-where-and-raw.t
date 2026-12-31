use Test;

# The parameter of `given`, `with` and `if`: a `where` clause is checked, and
# `is raw` takes the topic's container.

plan 25;

throws-like { given 3 -> $x where 4 { flunk 'the block runs' } },
    X::TypeCheck::Binding::Parameter, 'given -> $x where';
throws-like { given 3 -> $_ where 4 { flunk 'the block runs' } },
    X::TypeCheck::Binding::Parameter, 'given -> $_ where';
throws-like { given 3 -> $x is copy where 4 { flunk 'the block runs' } },
    X::TypeCheck::Binding::Parameter, 'given -> $x is copy where';
{
    my $a = 4;
    dies-ok { given $a -> $x is rw where 5 { $x = 1 } }, 'given -> $x is rw where';
    dies-ok { given $a -> $x is raw where 5 { $x = 1 } }, 'given -> $x is raw where';
    dies-ok { with $a -> $x where * > 4 { $x } }, 'with -> $x where';
    dies-ok { if $a -> $x where * > 4 { $x } }, 'if -> $x where';
    is $a, 4, 'the source is as it was';
    given $a -> $x where * > 3 { is $x, 4, 'a value the clause takes' }
    given $a -> $x is rw where * > 3 { $x = 1 }
    is $a, 1, 'is rw where writes';
}
{
    my @a = 4, 5;
    dies-ok { given @a -> @x where *.elems > 2 { @x.push(3) } }, 'given -> @x where';
    given @a -> @x where *.elems > 1 { @x.push(3) }
    is-deeply @a, [4, 5, 3], '@x is the topic';
}
{
    sub f($a) { given $a -> $x where * > 3 { return 'big' }; 'small' }
    is f(4), 'big', 'return from such a block';
    is (do given 4 -> $x where 4 { $x + 1 }), 5, 'its value';
}

{
    my $a = 3;
    given $a -> $x is raw { $x++; is $x, 4, 'is raw writes' }
    is $a, 4, 'to the source';
    given $a -> Int $x is raw { $x++ }
    is $a, 5, 'with a type';
    with $a -> $x is raw { $x++ }
    is $a, 6, 'with -> $x is raw';
    my @a = 1, 2;
    given @a[0] -> $x is raw { $x = 7 }
    is-deeply @a, [7, 2], 'an element';
    my %h;
    given %h<q> -> $x is raw { $x = 7 }
    is-deeply %h, %(q => 7), 'an element that did not exist';
    given %h<r> -> $x is raw { $x.defined }
    is-deeply %h, %(q => 7), 'a read makes none';
}
dies-ok { given 3 -> $x is raw { $x = 7 } }, 'a value in no container is refused';
dies-ok { given 3 -> $x is raw { $x++ } }, 'by ++ too';
{
    my @a = 1, 2;
    dies-ok { given @a -> $x is raw { $x = 7 } }, 'an array is no scalar container';
    given @a -> $x is raw { $x.push(3) }
    is-deeply @a, [1, 2, 3], 'but it is the array itself';
}
