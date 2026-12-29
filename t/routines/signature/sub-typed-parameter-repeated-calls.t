use Test;

# A sub that only returns or reads a parameter typed by a role or a class. Its
# first call binds in full and later ones take a remembered path, so each case
# is called several times, with the type's answer changing in between.

plan 14;

class Point { has $.x = 1 }
class Sub3 is Point { has $.z = 3 }
role Named { method n { 'named' } }

sub times(&code) { join '|', (code() for ^4) }
sub refused(&code) { try { code(); return 'lived' }; $!.^name }

sub pos(Positional $x) { $x }
is times({ pos([1, 2]).elems }), '2|2|2|2', 'an Array for Positional';
is times({ pos((1, 2, 3)).elems }), '3|3|3|3', 'a List for Positional';
is times({ refused { pos(|(5,)) } }), ('X::TypeCheck::Binding::Parameter' xx 4).join('|'), 'an Int is refused';
is pos([4]).elems, 1, 'an Array again after a refusal';

{
    my @a = 1, 2;
    pos(@a) for ^3;
    pos(@a).push(3);
    is @a.elems, 3, 'the parameter is the caller\'s own array';
}

sub assoc(Associative $h) { $h<a> }
is times({ assoc({ a => 5 }) }), '5|5|5|5', 'a Hash for Associative';

sub point(Point $p) { $p.x }
is times({ point(Point.new) ~ point(Sub3.new(:x(7))) }), '17|17|17|17', 'a class and its subclass';
is times({ refused { point(|("s",)) } }), ('X::TypeCheck::Binding::Parameter' xx 4).join('|'), 'a Str is refused';

{
    # The caller has a class of the same name: the parameter's type is the one
    # its own scope sees.
    my class Point { has $.x = 9 }
    is times({ refused { point(|(Point.new,)) } }), ('X::TypeCheck::Binding::Parameter' xx 4).join('|'),
        'a caller\'s class of the same name is another type';
}
is point(Point.new), 1, 'and the outer one still binds';

{
    # A new type between the calls makes every remembered answer stale.
    my @got;
    for ^3 -> $i {
        EVAL "class Made$i \{ \}";
        @got.push: point(Point.new(:x($i)));
        @got.push: refused { point(|(5,)) };
    }
    is @got.join(' '), (^3).map({ "$_ X::TypeCheck::Binding::Parameter" }).join(' '), 'types declared between the calls';
}

{
    sub named(Named $o) { $o.n }
    is times({ named('x' but Named) }), 'named|named|named|named', 'a role mixed into a value';
    is times({ refused { named(|('x',)) } }), ('X::TypeCheck::Binding::Parameter' xx 4).join('|'), 'the value without it';
}

{
    sub twice(Point $p, Int $n) { $p.x * $n }
    is (1..5).map({ twice(Point.new(:x($_)), 2) }).join(' '), '2 4 6 8 10', 'beside a parameter of a core type';
}
