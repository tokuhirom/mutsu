use lib 't/lib';
use Test;

# A qualified bareword names the type, not an `our sub` of the same
# qualified name (#22277, Result's `Result::Ok.new` inside `our sub Ok`).
# Values are rakudo's.

plan 4;

use OurSubSameNameAsClass;

my $r = Ok(5);
isa-ok $r, OurSubSameNameAsClass::Ok, "the sub builds the class through its qualified name";
is $r.value, 5, 'with the value it was given';
is OurSubSameNameAsClass::Ok.new(:value(3)).value, 3, 'the bare qualified term is the type';
is &OurSubSameNameAsClass::Ok(7).value, 7, 'the sub stays reachable with its sigil';
