use lib $?FILE.IO.parent(2).child("lib");
use Test;
use OurVarTraits;

# The container traits and the element type of an `our` variable belong to the
# variable, whichever code assigns it (#26072, #26074).

plan 24;

@OurVarTraits::d = 1, 2;
is @OurVarTraits::d[9], 5, "a typed array of a loaded module keeps its default";
is @OurVarTraits::d.default, 5, ".default of the typed array";
@OurVarTraits::u = 1, 2;
is @OurVarTraits::u[9], 5, "an untyped array keeps its default";
@OurVarTraits::u[0] = Nil;
is-deeply @OurVarTraits::u.List, (5, 2), "Nil stores the default in an element";
%OurVarTraits::h = a => 1;
is %OurVarTraits::h<z>, 7, "a hash keeps its default";
is $OurVarTraits::e, 4, "a scalar starts as its default";
is read-e(), 4, "a routine of the module reads it too";
$OurVarTraits::e = 9;
is reset-e(), 4, "Nil resets to the default inside the module";
$OurVarTraits::e = 9;
$OurVarTraits::e = Nil;
is $OurVarTraits::e, 4, "and outside of it";

module M {
    our @u is default(5);
    our %h is default(5);
    our Int $e is default(4);
    our Int %c;
    our Int @d;
    our sub read-e { $e }
    our sub store-c { %c = a => "s" }
}
@M::u = 1, 2;
is @M::u[9], 5, "array of a module of the same file";
%M::h = a => 1;
is %M::h<z>, 5, "hash of a module of the same file";
is M::read-e(), 4, "scalar read by a routine of the module";

throws-like { %OurVarTraits::c = a => "s" }, X::TypeCheck::Assignment,
    message => /'element of %c; expected Int'/, "a typed hash of a loaded module";
throws-like { %M::c = a => "s" }, X::TypeCheck::Assignment,
    message => /'element of %c; expected Int'/, "a typed hash of a module";
throws-like { M::store-c() }, X::TypeCheck::Assignment,
    message => /'element of %c; expected Int'/, "assigned by a routine of the module";
throws-like { @M::d = "s" }, X::TypeCheck::Assignment,
    message => /'element of @d; expected Int'/, "a typed array of a module";

sub the-hash is rw { %M::c }
throws-like { the-hash() = a => "s" }, X::TypeCheck::Assignment,
    message => /'element of %c; expected Int'/, "a typed hash that a routine answers";

our Int &f;
is &f.raku, "Callable[Int]", "a typed code variable starts as its own type";
is OurVarTraits::code-now().raku, "Callable[Int]", "so does that of a module";
&OurVarTraits::code = sub (--> Int) { 2 };
is OurVarTraits::code-now()(), 2, "which takes a routine of that type";
&f = sub (--> Int) { 3 };
is f(), 3, "and the one of the file does";

# Two packages, one bare name: each declaration sets its own variable.
module N { our Int $e is default(6); our sub read-e { $e } }
is N::read-e(), 6, "a second module's variable of the name has its own default";
is M::read-e(), 4, "and leaves that of the first";
my @seen;
for 1, 2 { our $again is default(4); @seen.push: $again; $again = Any }
is-deeply @seen, [4, Any], "a declaration that runs again keeps what was stored";
