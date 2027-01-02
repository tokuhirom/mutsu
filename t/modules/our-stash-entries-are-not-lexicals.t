use Test;

# An entry that a write to `@OUR::v`, `%OUR::v` or `%P::v` makes in the stash of
# a package is no variable that the bare name means, and `OUR::` is the stash of
# the package the code is written in, in every spelling.

plan 24;

our %h = a => 45;
our @a = 4, 5;
my %m = a => 4;

class MakesHash { method a { %OUR::h<a>++; %h }; method b { %h } }
is-deeply MakesHash.a, { a => 45 }, 'the file\'s %h after an entry was made in the class\'s stash';
is-deeply MakesHash.b, { a => 45 }, 'also in another method';
is %MakesHash::h<a>, 1, 'the entry is in the stash';
is-deeply %h, { a => 45 }, 'the file\'s %h is unchanged';

class MakesArray { method a { @OUR::a[0] = 9; @a } }
is-deeply MakesArray.a, [4, 5], 'the file\'s @a after an entry was made';
is @MakesArray::a[0], 9, 'the entry is in the stash';

class MakesBesideMy { method a { %OUR::m<b> = 9; %m } }
is-deeply MakesBesideMy.a, { a => 4 }, 'a `my` variable of the file';

class FromOutside { method a { %h } }
%FromOutside::h<a> = 7;
is-deeply FromOutside.a, { a => 45 }, 'an entry made by the full name';

class Declares { our @a = 1, 2; method a { @OUR::a.push: 9; @a } }
is-deeply Declares.a, [1, 2, 9], 'a declared `our @a` is the stash\'s';

is EVAL(q:to/CODE/), 1, 'a declared `our %b` that is bound to an item';
my $held = { a => 1 };
class Binds { our %b := $held; method a { %b } }
Binds.a<a>
CODE

role MakesInRole { method a { %OUR::h<a>++; %h } }
class WithRole does MakesInRole { our %h = a => 3 }
is-deeply WithRole.a, { a => 45 }, 'a role\'s method means the file\'s %h';
is-deeply %WithRole::h, { a => 3 }, 'the class\'s %h is unchanged';

class Keyed { method a { $OUR::v ~= "x"; %OUR::w<a>++ }; method b { OUR::<$v> }; method c { OUR::<%w> } }
Keyed.a;
is Keyed.b, 'x', 'OUR::<$v> in a method';
is Keyed.c<a>, 1, 'OUR::<%w> in a method';

class KeyedDeclared {
    our $v = 3;
    class Inner { }
    method b { OUR::<$v> }
    method c { { OUR::<$v> }() }
    method d { EVAL q/OUR::<$v>/ }
    method e { OUR::<Inner> }
}
is KeyedDeclared.b, 3, 'OUR::<$v> of a declared variable';
is KeyedDeclared.c, 3, 'in a block';
is KeyedDeclared.d, 3, 'in an EVAL';
ok KeyedDeclared.e === KeyedDeclared::Inner, 'OUR::<Inner> is the class of the package';

module Around {
    role R {
        method a { %OUR::z<a>++; 1 }
        method b { (1,).map({ EVAL q/%OUR::z<a>/ }).join }
        method c($x = %OUR::z<a>) { $x }
        method d { EVAL q/%OUR::z<a>/ }
    }
    class C does R { our %z = a => 29 }
}
Around::C.a;
is Around::C.b, 1, 'a role\'s entry from an EVAL in .map';
is Around::C.c, 1, 'from a parameter\'s default';
is Around::C.d, 1, 'from an EVAL';
is %Around::C::z<a>, 29, 'the class\'s %z is unchanged';

class Default { method m($x = %OUR::n<a>, $y = @OUR::n[0]) { "$x $y" } }
%Default::n<a> = 1;
@Default::n[0] = 2;
is Default.m, '1 2', 'the defaults of a class\'s method';

role Param[::T] { method a { %OUR::p<a>++; 1 }; method c($x = %OUR::p<a>) { $x } }
class WithParam does Param[Int] { }
WithParam.a;
is WithParam.c, 1, 'a parameterized role';
