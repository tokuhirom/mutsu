use Test;

# A class that inherits from `Real` (`is Real`) and one that composes it
# (`does Real`) both get its methods, computed through the class's `Bridge`
# (#23388).

plan 60;

my class Inherits is Real {
    has $.v;
    method Bridge { $.v.Num }
}
my class Composes does Real {
    has $.v;
    method Bridge { $.v.Num }
}

for Inherits, Composes -> $class {
    my $name = $class.^name;
    my $n = $class.new(v => 4);
    is $n.floor, 4, "$name.floor";
    is $n.ceiling, 4, "$name.ceiling";
    is $n.round, 4, "$name.round";
    is $n.truncate, 4, "$name.truncate";
    is $n.sqrt, 2, "$name.sqrt";
    is $n.sign, 1, "$name.sign";
    is $n.log2, 2, "$name.log2";
    is $n.exp(2), 16, "$name.exp with a base";
    is $n.succ, 5, "$name.succ";
    is $n.Int, 4, "$name.Int";
    is $n.Str, '4', "$name.Str";
    ok ?$n, "$name.Bool";
    ok $n.Numeric === $n, "$name.Numeric is the invocant";
    ok $n.conj === $n, "$name.conj is the invocant";
    ok $n.abs === $n, "$name.abs of a positive value is the invocant";

    is sqrt($n), 2, "sqrt($name)";
    is log2($n), 2, "log2($name)";
    is-approx log10($n), 0.6020599913279623, "log10($name)";
    is-approx log($n), 1.3862943611198906, "log($name)";
    is log($n, 2), 2, "log($name) with a base";
    is exp($n, 2), 16, "exp($name) with a base";
    is floor($n), 4, "floor($name)";
    is round($n, 3), 3, "round($name) to a scale";
    is roots($n, 2).elems, 2, "roots($name)";
    is $n + 1, 5, "$name + 1";
    dies-ok { is-prime($n) }, "is-prime($name) is no method of Real";
}

# a class's own method answers the routine
{
    my class Own is Real {
        method Bridge { 4e0 }
        method sqrt { 'own' }
    }
    is Own.new.sqrt, 'own', 'an own sqrt';
    is sqrt(Own.new), 'own', 'the routine calls it';
}

# a parent's Bridge
{
    my class Parent is Real { }
    my class Child is Parent { method Bridge { 9 } }
    is Child.new.sqrt, 3, 'a grandchild of Real with a Bridge';
    is Child.new.floor, 9, 'and its floor';
}

# Num in place of Bridge
{
    my class ByNum is Real { method Num { 4e0 } }
    is ByNum.new.sqrt, 2, 'a Num method serves as the Bridge';
    is ByNum.new.floor, 4, 'for every method';
}

# a subclass of a number
{
    my class Count is Int { }
    is sqrt(Count.new(4)), 2, 'sqrt of a subclass of Int';
    is log2(Count.new(8)), 3, 'log2 of one';
}
