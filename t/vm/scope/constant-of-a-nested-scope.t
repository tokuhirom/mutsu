use Test;

# A constant that hides an outer one is the package's from then on; the name
# itself keeps meaning the constant of its scope (#25029).

our constant A = 1;
{ our constant A = 2; is A, 2, 'the inner constant in its block' }
is A, 1, 'the outer one after it';
is OUR::A, 2, 'the package has the last one';
is GLOBAL::A, 2, 'also under its full name';
is ::("OUR::A"), 2, 'and by a symbolic name';

constant B = 1;
{ my constant B = 2; }
is OUR::B, 1, 'a my constant is not the package\'s';

our constant @C = 1, 2;
{ our constant @C = 3, 4; }
is-deeply @C, (1, 2), 'an array constant';
is-deeply @OUR::C, (3, 4), 'in the package';

our constant $D = 1;
sub inner { our constant $D = 2; $D }
is inner(), 2, 'a scalar constant in a sub';
is $D, 1, 'and outside of it';
is $OUR::D, 2, 'and in the package';

module M {
    our constant E = [1];
    our sub reads { E }
    { our constant E = [2]; our sub inner-reads { E } }
    our sub reads-later { E }
}
is-deeply M::E, [2], 'a constant of a module';
is-deeply M::reads(), [1], 'a sub reads the one of its scope';
is-deeply M::reads-later(), [1], 'also after the inner block';
is-deeply M::inner-reads(), [2], 'and one in the block its own';

constant F = 1;
module N { constant F = 2; our sub f { F } }
is N::F, 2, 'a module\'s constant beside the file\'s of that name';
is N::f(), 2, 'in the module';
is F, 1, 'and the file\'s own';

# The BEGIN phase runs the module ahead of the rest.
module P {
    constant G = [1];
    our sub g { G }
    { constant G = [2] }
}
BEGIN is-deeply P::g(), [1], 'at BEGIN time';
is-deeply P::g(), [1], 'and at run time';

# One that aliases a variable is declared as a binding.
module Q {
    constant H = my $x = 5;
    our sub h { H }
    { constant H = my $y = 6; is H, 6, 'an aliasing constant in its block' }
}
is Q::h(), 5, 'a sub reads the aliasing one of its scope';
is Q::H, 6, 'the package has the last one';

done-testing;
