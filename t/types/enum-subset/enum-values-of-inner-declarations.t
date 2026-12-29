use Test;

# An `enum` with computed values, declared inside code or without a name:
# rakudo computes the values once, while it compiles the declaration (#25190).

plan 26;

{
    my @seen;
    sub f { my enum E (a => rand); @seen.push(a.value); E.enums<a> == a.value }
    ok f(), 'the keys of a my enum in a routine have its values';
    f();
    is @seen[0], @seen[1], '... which are computed once';
}

{
    sub f {
        constant @n = <x y>;
        my enum E (@n);
        my $known = BEGIN E.enums.elems;
        my $value = BEGIN y.value;
        ($known, $value, E(1).key)
    }
    is-deeply f(), (2, 1, 'y'), 'a BEGIN behind it finds the enum and its computed keys';
}

{
    sub f {
        sub h { 9 }
        my class K { method v { 6 } }
        my enum D <p q>;
        my enum E (a => h(), b => K.v, c => q.value);
        (a.value, b.value, c.value)
    }
    is-deeply f(), (9, 6, 1), 'the values may use the routines and types of the scope';
    is-deeply f(), (9, 6, 1), '... in every call';
}

{
    sub f {
        my enum D (<p q>.map(*.uc));
        my enum E (D.enums.map({ .key ~ 'x' => .value }));
        E.enums
    }
    is-deeply f(), Map.new((Px => 0, Qx => 1)), 'the values may use an enum before it';
}

{
    my $made = do {
        my $f = { my enum E (<a b>.map({ $_ => 5 })); b };
        ($f(), $f())
    };
    is $made[0].value, 5, 'a closure gives out a value';
    ok $made[0] === $made[1], '... of one type';
}

my @seen;
for 1..2 { my enum E (a => rand); @seen.push(a.value) }
is @seen[0], @seen[1], 'a loop body computes the values once';

class InMethod {
    my constant K = 7;
    method m { my enum E (a => K + 1); a.value }
}
is InMethod.m, 8, 'an enum in a method reads a constant of the class';

my $e = enum (<ka kb>.map({ $_ => 5 }));
is-deeply $e, Map.new((ka => 5, kb => 5)), 'a nameless enum in an expression';
is kb.value, 5, '... declares its keys';

# The keys of a class body's `my enum`.
class A {
    my enum E (<ca cb>.map({ $_ => 5 }));
    method m { cb.value }
    method n { { ca.key }() }
    class B { method o { ca.value } }
}
is A.m, 5, 'a method reads a computed key of a my enum of its class';
is A.n, 'ca', '... from a block';
is A::B.o, 5, '... and so does a class inside';
nok A::<ca>:exists, '... which is no symbol of the class';

class Z {
    my enum E (<ca cb>.map({ $_ => 6 }));
    method m { cb.value }
}
is (A.m, Z.m), (5, 6), 'two classes with the same keys';

role R { my enum E (<ra rb>.map({ $_ => 4 })); method m { rb.value } }
class DoesR does R { }
is DoesR.m, 4, 'a role body has its own keys too';

# What has no value while the code compiles.
throws-like 'sub f($v) { my enum E (a => $v); a.value }; f(3)', Exception,
    'a parameter has no value yet', message => /'type object as a value for an enum'/;
throws-like 'my $v = 3; my $e = enum (a => $v)', Exception,
    'nor has a variable in a nameless enum', message => /'type object as a value for an enum'/;

# `enum E <$a>` declares a `$a`.
throws-like 'my $a = 1; enum Behind <$a b>;', X::Redeclaration, symbol => '$a',
    'an enum key spelled like a variable of the scope';
throws-like 'enum Ahead <@a b>; my @a;', X::Redeclaration, symbol => '@a',
    '... declared before it';
lives-ok { EVAL 'my $a = 1; { my enum E <$a b>; b.value }' }, 'an outer variable is another one';

sub output(Str $program) {
    my $proc = run $*EXECUTABLE, '-e', $program, :out, :err;
    $proc.out.slurp(:close) ~ $proc.err.slurp(:close);
}
my $worry = 'No values supplied to enum (does @n need to be declared constant?)';
given output 'sub f { my @n = <x y>; my enum E (@n); print E.enums.elems }; f; f' {
    ok .contains($worry) && .contains('00'), 'a worry in a routine, whose enum stays empty';
}
ok output('my @n = <x y>; my $e = enum (@n)').contains($worry), 'a worry for a nameless enum';
ok output('EVAL q[my @n = <x y>; enum E (@n)]').contains('at EVAL_0:1'), 'a worry in an EVAL names it';
