use v6;
use Test;

# A native type as a role's argument makes the role's attributes ordinary ones
# of the boxed type.

plan 11;

role R[::T] {
    has T $.x is rw;
    has T @.y;
}

class A does R[int] { }
class B does R[str] { }

is A.new.x.raku, 'Int', 'an unset attribute is the boxed type';
is B.new.x.raku, 'Str', 'also for str';
is R[int].new.x.raku, 'Int', 'and for the role itself';
is R[num].new.x.raku, 'Num', 'and for num';
is A.new(x => 5).x, 5, 'the constructor sets it';
is A.^attributes[0].type.^name, 'Int', 'the attribute has the boxed type';

my $r = R[uint8].new;
$r.x = 300;
is $r.x, 300, 'no width applies';
throws-like { $r.x = 'a' }, X::TypeCheck::Assignment, 'the type is checked';
$r.x = Int;
is $r.x.raku, 'Int', 'a type object can be stored';

my $a = A.new;
$a.y.push(3);
is $a.y.raku.contains('3'), True, 'an array attribute takes values';
throws-like { $a.y.push('a') }, X::TypeCheck::Assignment, 'and checks them';
