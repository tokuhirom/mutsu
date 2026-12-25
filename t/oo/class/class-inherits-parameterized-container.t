use v6;
use Test;

# A class that `is Array[Int]` or `is Hash[Int]` takes type arguments as one
# that `is Array` does, and its missing elements have the declared type.

plan 14;

class IntList is Array[Int] { method answer { 42 } }
class IntHash is Hash[Int] { }
class Deeper is IntHash { }

is IntList[Str].^name, 'IntList[Str]', 'a subclass of Array[Int] takes an argument';
{
    my $l = IntList[Str].new;
    $l.push('x');
    is-deeply $l[0], 'x', 'and holds the new type';
    is $l.answer, 42, 'with the methods of the class';
    ok $l ~~ IntList, 'it is still the class';
    throws-like { $l.push(4) }, X::TypeCheck::Assignment, 'it refuses the old type';
}
is IntList[Str].^mro.map(*.^name).join(' '),
    'IntList[Str] IntList Array[Int] Array List Cool Any Mu', 'its MRO';
is IntHash[Str].^name, 'IntHash[Str]', 'a subclass of Hash[Int] takes an argument';

is-deeply IntHash<a>, Int, 'a key of a subclass of Hash[Int]';
is-deeply IntHash<a b>, (Int, Int), 'a slice of keys';
is-deeply Deeper<a>, Int, 'through two classes';
{
    my $x = IntList;
    is-deeply $x[0], Int, 'an element of a subclass of Array[Int] in a variable';
}
is Hash[Int:D]<a>.^name, 'Int:D', 'the smiley of a value type is kept';
is Hash[Int:D, Str:D]<a>.^name, 'Int:D', 'before a key type';
{
    my $x = Array[Int:D];
    is $x[0].^name, 'Int:D', 'and of an element type';
}
