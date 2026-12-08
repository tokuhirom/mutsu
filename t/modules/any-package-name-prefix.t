use Test;

# A package name whose first component is a CORE term keyword (`Any::Grepper`,
# `Nil::X`) is a package name, not the keyword followed by `::Name` (#20459).

plan 7;

class Any::Grepper { method hi { 'grep' } }
class Nil::X { }

is Any::Grepper.^name, 'Any::Grepper', 'Any::Name as a term';
nok 3 ~~ Any::Grepper, 'smartmatch against it';
ok Any::Grepper.new ~~ Any::Grepper, 'an instance matches';
is Any::Grepper.new.hi, 'grep', 'a method call on it';
is Nil::X.^name, 'Nil::X', 'Nil::Name too';

my $r;
if (3 ~~ Any::Grepper)
{
    $r = 'yes';
} else { $r = 'no' }
is $r, 'no', 'in a parenthesized condition with the block on the next line';

is Any.^name, 'Any', 'the keyword alone is still Any';
