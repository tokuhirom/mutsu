use Test;

plan 56;

# A closure's parameter typed with a class, role or subset of the program:
# the same checks on every call, whichever call path the closure takes.

class P { has $.v = 1 }
class Q is P { }
class Other { }
role R { method r { 'r' } }
class WithR does R { }
subset Small of Int where * < 10;
class It does Iterable { method iterator { (1, 2).iterator } }

{
    my &c = -> P $x { $x.v };
    for ^3 {
        is c(P.new(v => 5)), 5, 'an instance';
        is c(Q.new), 1, 'an instance of a subclass';
        throws-like { c(Other.new) }, X::TypeCheck::Binding::Parameter, 'another class';
        throws-like { c(3) }, X::TypeCheck::Binding::Parameter, 'an Int';
    }
    my &t = -> P $x { $x.^name };
    is t(P), 'P', 'the type object';
    is t(Q), 'Q', 'the type object of a subclass';
}

{
    my &c = -> P:D $x, $y { $x.v + $y };
    for ^3 {
        is c(P.new(v => 2), 3), 5, ':D takes an instance';
        dies-ok { c(P, 3) }, 'and no type object';
    }
}

{
    my &c = -> R $x { $x.r };
    for ^3 {
        is c(WithR.new), 'r', 'a role';
        dies-ok { c(P.new) }, 'an object without it';
    }
}

{
    my &c = -> Small $x { $x + 1 };
    for 3, 4 {
        is c($_), $_ + 1, 'a subset';
        dies-ok { c(12) }, 'its where refuses';
    }
}

{
    my &c = -> It $x { $x.VAR.^name };
    my &d = -> P $x { $x.VAR.^name };
    is c(It.new), c(It.new), 'an Iterable class binds the same each time';
    is d(P.new), d(P.new), 'and one that is not';
}

{
    # Two types of one name in two scopes.
    my @c;
    { my class L { method n { 'first' } }; my &f = -> L $x { $x.n }; @c.push: &f, L.new }
    { my class L { method n { 'second' } }; my &f = -> L $x { $x.n }; @c.push: &f, L.new }
    my (&f, $f, &g, $g) = @c;
    for ^2 {
        is f($f), 'first', 'the first L';
        is g($g), 'second', 'the second L';
        dies-ok { f($g) }, 'one is not the other';
    }
}

{
    role Box[::T] { method m { -> T $x { $x.^name } } }
    my $i = Box[Int].new.m;
    my $p = Box[P].new.m;
    for ^2 {
        is $i(3), 'Int', 'a role argument';
        is $p(P.new), 'P', 'another one of the same block';
        dies-ok { $i(P.new) }, 'and each checks its own';
    }
}

{
    my &c = -> P $x, *@r { $x.v + @r.elems };
    is c(P.new, 7, 8) + c(P.new), 4, 'with a slurpy';
    my &d = -> P $x, :$k = 2 { $x.v + $k };
    is d(P.new) + d(P.new, :k(5)), 9, 'with a named parameter';
}

{
    my &c = -> @l, :$k = 2 { @l.elems + $k };
    my &d = -> $x is copy = 5, :$n { $x++; "$x {$n.defined}" };
    my &e = -> $x, @l? { @l.push(1); @l.elems };
    my @mine = 1, 2;
    for ^2 {
        is c(@mine), 4, 'an array and a default';
        is c(@mine, :k(7)), 9, 'an array and a named argument';
        is d(), '6 False', 'a copy of the default';
        is d(1, :n(0)), '2 True', 'a copy of the argument';
        is e(1), 1, 'an optional array is fresh in each call';
    }
}
