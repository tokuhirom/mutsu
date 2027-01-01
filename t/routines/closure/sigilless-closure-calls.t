use Test;

# A closure with a `\x` parameter binds the argument's own container, whatever
# the body does with it. Everything runs twice: the second call of a closure
# can take another path than the first.

plan 46;

sub set-rw($x is rw) { $x = 4; $x }
sub set-term(\x) { x = 9; x }
sub plain($x) { $x + 1 }
class O { has $.a is rw = 1; method set(\x) { x = 8; x }; method add($x) { $x + 10 } }
my $ob = O.new;

# Variables of the caller's own frame.
{
    my &store = -> \x { x = x + 1; x };
    my $v = 1;
    is store($v), 2, 'a store answers the new value';
    is store($v), 3, 'again';
    is $v, 3, 'the variable was written';
    my @a = 1, 2;
    is store(@a[1]), 3, 'an element';
    is store(@a[1]), 4, 'again';
    is-deeply @a, [1, 4], 'the element was written';
    my %h = a => 1;
    store(%h<a>) for ^2;
    is %h<a>, 3, 'a hash value was written';
    store($ob.a) for ^2;
    is $ob.a, 3, 'an rw accessor was written';
}

# A value has no container.
{
    my &store = -> \x { x = 7; x };
    for ^2 {
        throws-like { store(5) }, X::Assignment::RO, "a literal is refused ($_)";
        my $v = 5;
        throws-like { store($v + 1) }, X::Assignment::RO, "a result is refused ($_)";
    }
    my $v = 5;
    is store($v), 7, 'a variable after the refusals';
}

# The parameter handed on, from a block that closes over the variable.
{
    my $v = 3;
    my &f = -> \x { set-rw(x) };
    { is f($v), 4, "to an is rw parameter ($_)" for ^2 }();
    is $v, 4, 'the variable was written';
}
{
    my $w = 3;
    my &f = -> \x { set-term(x) };
    { is f($w), 9, "to a term parameter ($_)" for ^2 }();
    is $w, 9, 'the variable was written';
}
{
    my $w = 3;
    my &f = -> \x { $ob.set(x) };
    { is f($w), 8, "to a method's term ($_)" for ^2 }();
    is $w, 8, 'the variable was written';
}
{
    my $w = 3;
    my &f = -> \x { my &k = { x }; set-rw(x) + k() };
    { is f($w), 8, "beside a closure over the parameter ($_)" for ^2 }();
    is $w, 4, 'the variable was written';
}

# An earlier closure's read-only parameter of the name does not stick.
{
    my &ro = -> \x { my &k = { x }; k() };
    my &rw = -> \x { set-rw(x) };
    my $v = 1;
    for ^2 {
        is ro(5), 5, "a value ($_)";
        $v = 1;
        is rw($v), 4, "then a variable ($_)";
    }
}

# What the body computes with.
{
    my &call = -> \x { plain(x) };
    my &meth = -> \x { $ob.add(x) };
    my &pair = -> \x { (x) => 1 };
    my &list = -> \x { [x, 1] };
    my &two  = -> \x, $y { x = $y; x };
    my $v = 2;
    for ^2 {
        is call($v), 3, "a plain parameter ($_)";
        is meth($v), 12, "a method argument ($_)";
        is-deeply pair($v), (2 => 1), "a pair ($_)";
        is-deeply list($v), [2, 1], "a list ($_)";
    }
    two($v, $_) for 5, 6;
    is $v, 6, 'beside a plain parameter';
}

# A body that answers the container itself.
{
    my $v = 1;
    my &id = -> \x { x };
    $_++ for id($v), id($v);
    is $v, 3, 'the container is answered';
}

# Loops hand over the elements.
{
    my @a = 1, 2, 3;
    @a.map(-> \x { set-rw(x) }).eager;
    is-deeply @a, [4, 4, 4], '.map';
    my @b = 1, 2, 3;
    is-deeply @b.grep(-> \x { x = x * 2; x > 2 }).List, (4, 6), '.grep';
    is-deeply @b, [2, 4, 6], 'the elements were written';
    my @c = 1, 2, 3;
    is @c.first(-> \x { plain(x) == 3 }), 2, '.first';
    my @d = 1, 2, 3, 4;
    @d.map(-> \x, \y { (x, y) = (y, x) }).eager;
    is-deeply @d, [2, 1, 4, 3], 'two at a time';
}

# A typed aggregate keeps its type.
{
    my Int @t = 1, 2;
    my &store = -> \x { x[0] = 'no' };
    throws-like { store(@t) }, X::TypeCheck::Assignment, 'a typed array refuses' for ^2;
}
