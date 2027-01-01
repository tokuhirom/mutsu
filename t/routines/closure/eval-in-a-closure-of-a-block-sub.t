use Test;
use MONKEY-SEE-NO-EVAL;

# A block in the body of a package has variables that outlive it in the
# routines it declares. An `EVAL` in a closure means them as the closure does,
# and the `&name` of an `our proto` stays in the package (#25850).

plan 32;

my $z = 9;

class Subs {
    {
        my $z = 2;
        my $only = 3;
        our sub nested   { { EVAL q[$z] }() }
        our sub deeper   { { { EVAL q[$z] }() }() }
        our sub mapped   { (1, 2).map({ EVAL q[$z] }).join }
        our sub started  { await start { EVAL q[$z] } }
        our sub returned { return { EVAL q[$z++] } }
        our sub value    { $z }
        our sub own      { my $z = 7; { EVAL q[$z] }() }
        our sub unnamed  { { EVAL q[$only] }() }
        our sub call(&c) { c() ~ $z }
    }
}
is Subs::nested(), 2, 'a closure of an our sub';
is Subs::deeper(), 2, 'a closure in a closure';
is Subs::mapped(), '22', 'the block of a map';
is Subs::started(), 2, 'a start block';
is Subs::own(), 7, 'the variable of the sub is nearer';
is Subs::unnamed(), 3, 'a variable with no namesake outside';
is Subs::call({ EVAL '$z' }), '92', 'a block handed to the sub means its own variable';
Subs::returned()();
is Subs::value(), 3, 'a write reaches the variable of the block';
is $z, 9, 'and not the one of the file';
is Subs::call({ EVAL '$z = 4' }), '43', 'a write of a block handed to the sub';
is $z, 4, 'reaches the variable of the file';
$z = 9;

class Methods {
    my $outer = 4;
    {
        my $z = 2;
        my $outer = 5;
        my @list = 2, 3;
        method direct  { EVAL q[$outer] }
        method nested  { { EVAL q[$z] }() }
        method mapped  { (1, 2).map({ EVAL q[$outer] }).join }
        method list    { { EVAL q[@list.elems] }() }
        method write   { { EVAL q[$z = 5] }(); $z }
    }
    method outer { { EVAL q[$outer] }() }
}
is Methods.direct, 5, 'an EVAL in a method of a block';
is Methods.nested, 2, 'a closure of such a method';
is Methods.mapped, '55', 'the block of a map in it';
is Methods.list, 2, 'an array of the block';
is Methods.outer, 4, 'a method of the class means the variable of the class';
is Methods.write, 5, 'a write in a closure of a method';
is $z, 9, 'leaves the one of the file alone';

{
    our proto sub counted($x) {*}
    my $n = 0;
    multi sub counted(Int $x) { ++$n }
    multi sub counted(Str $x) { "s$x" }
}
is &OUR::counted(1), 1, '&OUR::name of a proto of a block';
is OUR::<&counted>(1), 2, 'through the stash';
is GLOBAL::counted('x'), 'sx', 'called by its full name';
is &OUR::counted.candidates.elems, 2, 'with its candidates';

{
    our proto sub alone($x) { "p$x" }
}
is &OUR::alone(1), 'p1', 'a proto that answers itself';

EVAL 'our proto sub evalled($x) {*}; multi sub evalled(Int $x) { "e$x" }';
is &OUR::evalled(1), 'e1', 'a proto of an EVAL';

sub beside($x) { "other" }
{
    our proto sub beside($x) {*}
    multi sub beside(Int $x) { "block" }
}
is beside(1) ~ &OUR::beside(1), 'otherblock', 'the bare name means the routine beside the block';

class Hides {
    {
        my $x = "B";
        our sub parameter($x) { my $c = { EVAL(q[$x]) ~ $x }; $c() }
        our sub own() { my $x = "A"; { EVAL(q[$x]) ~ $x }() }
        our sub written($x is copy) { { EVAL(q[$x ~= 2]); $x }() ~ $x }
        our sub nested($x) { { my $x = "C"; { EVAL(q[$x]) ~ $x }() } }
        our sub mapped($x) { (1,).map({ EVAL(q[$x]) ~ $x }).join }
        our sub elsewhere() { { my $x = "C" }; { EVAL(q[$x]) }() }
        our sub direct() { { my $x = "C" }; EVAL(q[$x]) }
    }
}
is Hides::parameter("A"), 'AA', 'a parameter of the sub hides the variable of the block';
is Hides::own(), 'AA', 'so does a variable of the sub';
is Hides::written("A"), 'A2A2', 'and a write reaches the one of the sub';
is Hides::nested("A"), 'CC', 'so does one of a block in the sub';
is Hides::mapped("A"), 'AA', 'in the block of a map too';
is Hides::elsewhere(), 'B', 'one of another block in the sub does not';
is Hides::direct(), 'B', 'nor for an EVAL of the sub itself';
