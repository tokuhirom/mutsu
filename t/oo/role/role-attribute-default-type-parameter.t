use Test;

# `is default(T)` with a type parameter of the role is the argument (#24992).

plan 7;

role R[::T] { has $.v is rw is default(T) }
my $o = R[Int].new;
is $o.v.raku, 'Int', 'the start value';
$o.v = 3;
is $o.v, 3, 'an assigned value';
$o.v = Nil;
is $o.v.raku, 'Int', 'Nil restores the argument';

role Typed[::T] { has T $.v is rw is default(T) }
class C does Typed[Int] { }
class D does Typed[Str] { }
my $c = C.new(v => 3);
$c.v = Nil;
is $c.v.raku, 'Int', 'in a class that does the role';
my $d = D.new;
$d.v = Nil;
is $d.v.raku, 'Str', 'and in one with another argument';

role Elements[::T] { has @.v is rw is default(T) }
is Elements[Int].new.v[2].raku, 'Int', 'the elements of an array';
is Elements[Str].new.v[2].raku, 'Str', 'with another argument';
