use Test;

# A write to a variable stays in it when an enclosing scope has another
# variable of the same name, whatever that one is bound to.

plan 25;

{
    my @x = 'O',;
    my @d := @x;
    {
        my @d = 1, 2;
        @d>>++;
        is-deeply @d, [2, 3], 'hyper ++ writes the inner array';
        @d[0;0] = 7;
        is @d.raku, '[7, 3]', 'a multi-dimensional store writes the inner array';
    }
    is-deeply @d, ['O'], '... and leaves the bound outer one alone';
}

{
    my %x = a => 1;
    my %d := %x;
    {
        my %d = b => 2;
        %d>>++;
        is-deeply %d, %(b => 3), 'hyper ++ writes the inner hash';
        %d{1;2} = 7;
        is %d<1><2>, 7, 'a multi-dimensional store writes the inner hash';
        %d<q>{1;2} = 8;
        is %d<q><1><2>, 8, '... below another subscript too';
    }
    is-deeply %d, %(a => 1), '... and leaves the bound outer one alone';
}

{
    my @x = 'O',;
    my @d := @x;
    {
        my @d[2;2];
        @d[0;1] := 7;
        is @d[0;1], 7, 'a leaf of the inner shaped array is bound';
    }
    is-deeply @d, ['O'], '... and the outer array is as it was';
}

{
    my $e = 1;
    { my $e; $e<a>++;     is $e<a>, 1, '++ of an element makes the inner container' }
    { my $e; $e[1]++;     is $e.elems, 2, '... an array too' }
    { my $e; $e{1;2} = 1; is $e<1><2>, 1, 'a multi-dimensional store makes the inner container' }
    { my $e; $e.push(4);  is $e.elems, 1, '.push makes the inner container' }
    is $e, 1, '... and none of them wrote the outer variable';
}

# The outer variable is a parameter that stands for an element that does not
# exist yet: only a write through that parameter creates the element.
{
    my @d = 1,;
    -> $e is rw {
        { my $e; $e[0] = 7;           is $e[0], 7, 'an element of the inner variable' }
        { my $e; $e<a> = 7;           is $e<a>, 7, 'a key of the inner variable' }
        { my $e; $e.push(4);          is $e[0], 4, '.push on the inner variable' }
        { my $e = 5; $e++;            is $e, 6, 'a value of the inner variable' }
        { my @e = 5; my $e = @e; $e[0] = 7; is @e[0], 7, 'the array the inner variable holds' }
        nok $e.defined, 'the outer one still has no value';
    }(@d[2]);
    is @d.elems, 1, 'no element was created';
    -> $e is rw { { my $e; $e[0] = 7 }; $e = 9 }(@d[2]);
    is @d[2], 9, 'the outer parameter still creates it';
}

{
    my @d = 7,;
    {
        my @d = 1, 2;
        is sub { -> { @d.pop }() }(), 2, 'an anonymous sub sees the inner array';
        is-deeply @d, [1], '... and changes it';
    }
    is-deeply @d, [7], '... not the outer one';
}
