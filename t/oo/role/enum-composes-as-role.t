use Test;

# An enum composes as a role of its name: an attribute of the enum's type and
# one method per member.

plan 17;

enum Day <Sun Mon Tue>;
enum Word (one => 'x', two => 'y');

class Dated does Day { }
is Dated.new(Day => Mon).Day, Mon, 'the attribute is set by new';
is-deeply Dated.new(Day => Mon).Mon, True, 'the method of the member it has';
is-deeply Dated.new(Day => Mon).Sun, False, 'the method of another member';
is-deeply Dated.new.Day, Day, 'without a value the attribute is the enum';
is Dated.new(Day => Mon).raku, 'Dated.new(Day => Day::Mon)', '.raku has the attribute';
throws-like { Dated.new(Day => 5) }, X::TypeCheck::Assignment, 'a value that is no member is refused';
nok Dated.new(Day => Mon) ~~ Day, 'the object is not of the enum';
is Dated.^roles.map(*.^name).join(','), 'Day', 'the role has the name of the enum';

class Also { also does Day; }
is Also.new(Day => Tue).Day, Tue, 'also does';

role Holder does Day { }
class Held does Holder { }
is-deeply Held.new(Day => Mon).Mon, True, 'a role does an enum';

my $number = 5 but Day;
is $number, 5, 'but leaves the value what it is';
is $number.^name, 'Int+{Day}', 'the name of a value but an enum';
is-deeply $number.Day, Day, 'it has the attribute';

my $object = Dated.new(Day => Mon);
class Plain { has $.v }
my $plain = Plain.new(v => 2);
$plain does Day;
is $plain.v, 2, 'does keeps the attributes';
is-deeply $plain.Day, Day, 'does adds one';

module Shop { enum Size is export <Small Large>; class Shirt does Size { } }
is Shop::Shirt.new(Size => Shop::Small).Size, Shop::Small, 'an enum of a package';

{
    my enum Inner <in out>;
    my class Gate does Inner { }
    is Gate.new(Inner => out).Inner, out, 'a lexical enum and class';
}
