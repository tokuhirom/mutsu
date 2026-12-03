use Test;

# A pointy block whose value is one of its plain (read-only) scalar
# parameters hands out that parameter's own read-only Scalar, a fresh one per
# call (#17134). Every expected value was checked against rakudo.

plan 9;

my $a = 1;
my &g = -> $k { $k };

is g($a).VAR.^name, 'Scalar', 'the returned value is a Scalar';
ok !(g($a) =:= g($a)), 'two calls hand back distinct containers';
ok !(g($a) =:= $a), 'the container is not the caller variable';
is g(3).VAR.^name, 'Scalar', 'a literal argument gets one too';
is g($a), 1, 'it holds the argument value';

{
    my $r := g($a);
    throws-like { $r = 5 }, X::AdHoc,
        message => 'Cannot assign to a readonly variable or a value',
        'assigning through it is refused';
    is $a, 1, 'the caller variable is unchanged';
}

is-deeply (1, 2, 3).map(-> $x { $x * 2 }).List, (2, 4, 6), 'a computed value is unaffected';
is (-> $l { $l })((1, 2)).raku, '$(1, 2)', 'an itemized list argument keeps its shape';
