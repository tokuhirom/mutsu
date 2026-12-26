use Test;

# A store to a sigilless term of an enclosing scope is taken or refused by what
# that scope bound the term to. A term of the same name in the scope that calls
# the routine has no say.

{
    my \s = my $q = 5;
    sub inc { s++; s += 2; s = s + 1 }
    { my \s = 2; inc; is s, 2, "a caller's term is left alone" }
    is s, 9, "a sub stores into the container its own scope bound";
}

{
    my \s = my $q = 5;
    my &inc = { s++; s += 2; s = s + 1 };
    { my \s = 2; inc }
    is s, 9, 'the same in a block';
}

{
    my \s = my $q = 5;
    my class A { method m { s++; s += 2; s = s + 1 } }
    { my \s = 2; A.m }
    is s, 9, 'the same in a method';
}

{
    my \s = my $q = 5;
    sub f { s max= 9; s .= succ }
    { my \s = 2; f }
    is s, 10, 'max= and .=';
    sub g { (s, my $b) = 7, 8 }
    { my \s = 2; g }
    is s, 7, 'a list assignment';
}

{
    my \s = 5;
    sub store-it { s = 3 }
    sub inc { s++ }
    {
        my \s = my $ = 2;
        throws-like { store-it }, X::Assignment::RO, message => /'immutable Int (5)'/,
            "a value refuses the store, whatever the caller's term is";
        throws-like { inc }, X::Multi::NoMatch, 'and has no ++';
        is s, 2, "the caller's term is left alone";
    }
    is s, 5, 'and so is the value';
}

{
    my \s = [1, 2];
    sub f { s = 3, 4 }
    { my \s = 2; f }
    is-deeply s, [3, 4], 'an Array is assigned into';
    my \h = %(a => 1);
    sub g { h = b => 2 }
    { my \h = 2; g }
    is-deeply h, %(b => 2), 'and a Hash';
}

{
    my \s = my $q = 5;
    sub up($x is rw) { $x++ }
    sub f { up(s) }
    { my \s = 2; f }
    is s, 6, 'the container is handed to an "is rw" parameter';

    my \t = 5;
    sub g { up(t) }
    { my \t = my $ = 2; throws-like { g }, X::Parameter::RW, 'a value is not' }
}

{
    sub outer { my \s = my $ = 5; my sub f { s++; s }; { my \s = 3; f } }
    is outer, 6, 'a sub of a sub: container';
    sub other { my \s = 5; my sub f { s++; s }; { my \s = my $ = 3; f } }
    throws-like { other }, X::Multi::NoMatch, 'a sub of a sub: value';
}

module M { my \s = my $ = 5; our sub f { s++; s } }
{
    my \s = 3;
    is M::f, 6, 'a sub of a module';
    is s, 3, "the caller's term is left alone";
}

{
    sub make(\s) { sub { s++; s } }
    my $v = 3;
    my &c = make($v);
    { my \s = 3; is c, 4, 'a sigilless parameter that a closure keeps' }
    is $v, 4, 'is the variable of the call';
    throws-like { make(3)() }, X::Multi::NoMatch, 'or the value';
}

done-testing;
