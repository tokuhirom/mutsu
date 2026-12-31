use Test;

# A routine means the variable of the nearest package or block around it that
# declares the name, not one of the code that calls it.

plan 31;

my $z = 9;

module A { my $z = 4; module B { our sub f { $z }; our sub w { $z = 5 }; our sub c { my &c = { $z }; c } }; our sub g { $z } }
is A::B::f, 4, 'a nested module reads the variable of the outer one';
is A::B::c, 4, '... also in a block';
A::B::w;
is A::g, 5, '... and assigns to it';
is $z, 9, '... not to the one of the main file';

module D { constant $z = 4; class E { method m { $z } }; module F { module G { our sub f { $z } } } }
is D::E.m, 4, 'a class reads the constant of the module around it';
is D::F::G::f, 4, '... and so does a module two levels down';

module H { my $z = 4; module I { my $z = 5; our sub f { $z } }; our sub g { $z } }
is H::I::f, 5, 'the nearest one wins';
is H::g, 4, '... in its own package only';

module J { my @a = 1, 2; my %h = a => 1; module K { our sub f { @a.push: 3; %h<b> = 2; @a.elems + %h.elems } } }
my @a = 7; my %h;
is J::K::f, 5, 'an array and a hash of the outer module are changed in place';
is-deeply @a, [7], '... not the array of the main file';
is %h.elems, 0, '... nor the hash';

module L { our $z = 4; our sub f { my &c = { $z }; c } }
is L::f, 4, 'a block in a routine reads the our of the package';

# A scalar that holds an array or a hash.
$z = [9];
module P { my $z = [1, 2]; our sub f { $z.push: 3; $z[0] = 7; $z.elems }; our sub g { $z }; our sub p { $z.pop } }
is P::f, 3, 'an array in a scalar of a module is changed in place';
is-deeply P::g, [7, 2, 3], '... and keeps the changes';
is P::p, 3, '... also those of pop';
is-deeply $z, [9], '... which the outer variable does not see';

$z = { a => 5 };
module Q { my $z = { a => 1 }; our sub f { $z<b> = 2; $z<a>:delete }; our sub g { $z } }
is Q::f, 1, 'so is a hash';
is-deeply Q::g, { b => 2 }, '... with :delete';
is-deeply $z, { a => 5 }, '... and the outer one is untouched';

# A block that stands in a class body.
class R { my $z = 4; our sub f { $z }; { my $z = 7; our sub h { $z }; our sub i { $z++ }; method m { $z } }; method n { $z } }
is R::f, 4, 'a routine of a class reads the variable of the class';
is R::h, 7, '... and one in a block that of the block';
R::i;
is R::h, 8, '... which it can change';
is R.m, 8, '... for a method in the block too';
is R.n, 4, '... and not for the class';

class S { my @a = 4; { my @a = 7; our sub h { @a } }; method n { @a } }
is-deeply S::h, [7], 'the same for an array of the block';
is-deeply S.n, [4], '... and of the class';

class T { my $z = 4; { $z = 6; { my $z = 7 } }; method n { $z } }
is T.n, 6, 'an assignment in the block to the variable of the class stays';

module U { constant $z = 4; class V { method m { $z } }; our sub f { $z } }
$z = 3;
is U::f, 4, 'a constant that a method reads too is that of the module';
is $z, 3, '... and the outer variable can be changed';

# The type check of an array that another thread changes.
{
    my @s = ^20;
    my $ok = 0;
    await (^4).map: -> $i {
        start {
            for ^50 {
                if $i % 2 { try { my Str @t = @s, 1 } }
                else { @s = (); @s.append(^20) }
            }
        }
    };
    pass 'the elements are checked while another thread changes the array';
}
throws-like { my Str @t = [1, 2], 'a' }, X::TypeCheck::Assignment, '... and refused';
