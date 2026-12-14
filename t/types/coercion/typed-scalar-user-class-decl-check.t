use Test;

# `my Foo $x = ...` with a plain user class constraint: an instance of exactly
# that class takes the declaration check's short lane; subclasses, other
# classes, type objects, roles, lexical classes and a configured metaclass
# type check keep the full check.

plan 12;

class Point { has $.x }
class Sub3D is Point { has $.z }
class Other { }
role Shape { }
class Circle does Shape { }

class Holder {
    has $.pt = Point.new(x => 1);
    method exact  { my Point $p = $!pt; $p.x }
    method sub    { my Point $p = Sub3D.new(x => 2, z => 3); $p.z }
    method other  { my Point $p = Other.new; $p }
    method object { my Point $p = Point; $p.^name }
    method role   { my Shape $s = Circle.new; $s.^name }
}

my $h = Holder.new;
is ($h.exact for ^3).join(','), '1,1,1', 'an exact instance passes every time';
is $h.sub, 3, 'a subclass instance passes';
throws-like { $h.other }, X::TypeCheck::Assignment, 'an unrelated instance is refused';
is $h.object, 'Point', 'the type object passes';
is $h.role, 'Circle', 'a role constraint accepts a composing class';

{
    my $outer = Point.new(x => 1);
    my class Point { has $.y = 9 }
    my Point $lp = Point.new;
    is $lp.y, 9, 'a lexical class of the same name is its own type';
    throws-like { my Point $bad = $outer }, X::TypeCheck::Assignment,
        'the outer class instance is not the lexical class';
}

sub in-loop {
    my $n = 0;
    for ^5 { my Point $q = Point.new(x => $_); $n += $q.x }
    $n
}
is in-loop(), 10, 'a per-iteration typed declaration in a routine';

{
    my Point $d;
    is $d.^name, 'Point', 'a bare declaration holds the type object';
    $d = Point.new(x => 4);
    is $d.x, 4, 'and accepts an exact instance afterwards';
}

subset PosPoint of Point where *.x > 0;
my PosPoint $pp = Point.new(x => 5);
is $pp.x, 5, 'a subset of the class checks its where clause';
throws-like { my PosPoint $np = Point.new(x => -1) }, X::TypeCheck::Assignment,
    'and refuses an exact-class instance that fails it';
