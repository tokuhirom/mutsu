use Test;

# How a call of a block's sub binds its arguments does not depend on how the
# sub is reached: by name, from a closure, or from an EVAL.

plan 4;

{
    sub one(Str:D $x) { $x }
    throws-like { -> { my @a = 1, 2; one(|@a) }() }, Exception, message => /'Too many positionals'/,
        'the number of arguments is checked before their types';
}
{
    subset Int of Any where { $_ ~~ Str && $_ eq 'x' };
    sub alias(Int $x) { "got $x" }
    is (-> { alias('x') })(), 'got x', 'a subset with the name of a core type is the type of a parameter';
    dies-ok { -> { alias(3) }() }, 'and its `where` decides';
}
is EVAL(q[{ sub two($a, $b = $a + 1) { $a ~ $b }; -> { two(3) }() }]), '34',
    'a default of an EVAL block sub reads the parameter before it';
