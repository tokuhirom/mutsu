use Test;
use lib $?FILE.IO.parent(3).child('lib');
use MONKEY;
use ConstantsOfOneValue;

# A term and the constant of its file can hold the same value. Which of them
# a default reads, and writes to, is decided by the declaration.
plan 22;

constant C = ConstantsOfOneValue;
for 1, 2 -> $round {
    is C::Keyed::Own.new.a, 66, "a parameter with the constant's value ($round)";
    is C::Keyed::Other.new.a, 65, "a parameter with another value ($round)";
    is +C::Keyed::Key.new.a, 87, "the enum key ($round)";
    is C::Keyed::evaluated(), 66, "a constant of a block, in an EVAL ($round)";
    my $m = C::Within::M.new;
    is $m.a, 67, "the term of the package around the class ($round)";
    is $m.b, 68, "the term of the default ($round)";
    is C::plain().a, 66, "made in the module ($round)";
    is-deeply C::Plain.new.b, [66, 67], "made in the program ($round)";
}

my $q = 5;
my \COUNT = $q;
is C::Writes::M.new.a, 5, 'a default that counts up';
is C::Writes::n(), 6, "the module's variable counted";
is $q, 5, "the program's did not";

{
    my \KV = 66;
    is C::Plain.new.a, 66, 'a caller with an equal term';
}
{
    my \KV = 3;
    is C::Plain.new.a, 66, 'a caller with another term';
}
{
    my class KV { }
    is C::Plain.new.a, 66, 'a caller with a class of the name';
}
