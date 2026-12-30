use Test;

# The topic of `given LIST[0]` is the element itself. An element of a List or a
# Map is a value in no container, so nothing can be assigned to it.

plan 33;

sub refused(&code, $name) {
    throws-like &code, Exception, $name, message => /'immutable' | 'mutable arguments'/;
}

{
    my $t = (1, 2);
    refused { given $t[0] { $_ = 5 } }, '`$_ = 5`';
    refused { given $t[0] { $_++ } }, '`$_++`';
    refused { given $t[0] { --$_ } }, '`--$_`';
    refused { given $t[0] { $_ += 1 } }, '`$_ += 1`';
    refused { given $t[0] { .=succ } }, '`.=succ`';
    refused { with $t[0] { $_ = 5 } }, '`with`';
    refused { $_ = 5 given $t[0] }, 'statement modifier `given`';
    refused { my $r = do given $t[0] { $_ = 5 } }, '`do given`';
    refused { given $t[0] { given $_ { $_ = 3 } } }, 'nested `given $_`';
    is-deeply $t, $(1, 2), 'the list is as it was';
}
{
    my $t = ("abc", 2);
    refused { given $t[0] { $_ ~= "z" } }, '`$_ ~= "z"`';
    refused { given $t[0] { s/b/X/ } }, '`s///`';
    is $t[0], 'abc', 'the string is as it was';
}
{
    my $m = Map.new((a => 1));
    refused { given $m<a> { $_ = 5 } }, 'a value of a Map';
    is $m<a>, 1, 'the Map is as it was';
}
{
    my @a = (1, 2), 3;
    refused { given @a[0][0] { $_ = 5 } }, 'an element of a List in an Array';
    is-deeply @a[0], $(1, 2), 'the List in the Array is as it was';
    my @t := (1, 2);
    refused { given @t[0] { $_ = 5 } }, 'a List under an `@` name';
}
{
    my %h;
    %h<a> := 1;
    refused { given %h<a> { $_ += 1 } }, 'a hash entry bound to a value';
}

# What can be written still is.
{
    my $x = 3;
    my $t = ($x, 2);
    given $t[0] { $_ = 5 }
    is $x, 5, 'a variable in a List is assigned';
    given $t[0] { $_ += 1 }
    is $x, 6, 'and stepped';
}
{
    my $t = ([1], {a => 1});
    given $t[0] { .push(3) }
    given $t[1] { .<b> = 5; .<a>:delete }
    is-deeply $t[0], [1, 3], 'an Array in a List takes an element';
    is-deeply $t[1], {b => 5}, 'and a Hash an entry';
    given $t[0] { .=reverse }
    is-deeply $t[0], [3, 1], '`.=` writes the Array itself';
    given $t[0] -> @p { @p.push(4) }
    is-deeply $t[0], [3, 1, 4], 'an `@` parameter is the Array';
}
{
    my $m = Map.new((a => [1]));
    given $m<a> { .push(2) }
    is-deeply $m<a>, [1, 2], 'an Array in a Map takes an element';
}

# Reading.
{
    my $t = (1, (3, 4), a => 5);
    given $t[0] { is $_ + 1, 2, 'the topic reads as the value' }
    my $seen = do given $t[0] { when 1 { 'one' }; default { 'other' } };
    is $seen, 'one', '`when` matches it';
    given $t[1] { is .elems, 2, 'a List element has its elements' }
    given $t[1] { my @b = $_, 1; is @b.elems, 2, 'and is one item of a list' }
    given $t[2] { is .value, 5, 'a Pair element is the Pair' }
    my @k;
    given $t[0] { @k.push: $_ }
    @k[0]++;
    is-deeply @k, [2], 'a copy of the topic can be written';
    given $t[0] -> $v is copy { $v = 9; is $v, 9, '`is copy` can be written' }
}
