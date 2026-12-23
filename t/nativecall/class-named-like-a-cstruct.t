use Test;
use NativeCall;

# A class whose last name part is that of a CStruct elsewhere is no CStruct
# (#23374).
plan 3;

module SDL { our class Point is repr('CStruct') { has int32 $.x; has int32 $.y } }
module Pop { our class Point { has $.x; has $.y; has $.name = "p" } }
my $p = Pop::Point.new(x => 1.5, y => "a");
is $p.x, 1.5, 'attributes are not stored as C fields';
is $p.name, "p", 'an attribute the struct has not';
my @a = $p, Pop::Point.new(x => 2, y => 3);
is @a[0].y, "a", 'in an array';
