use Test;
plan 22;

# A `constant`, enum key or sigilless variable is seen where it is in scope
# only (#23633).
for '{ my constant Unseen = 3 }; Unseen',
    '{ my constant unseen = 3 }; unseen',
    '{ my enum Un <Aa Bb> }; Aa',
    '{ my \Unseen = 3 }; Unseen',
    'sub f { my constant Unseen = 3; Unseen }; f; Unseen',
    'for 1 { my enum Un <Aa> }; Aa',
    '{ my constant Unseen = 3 }; sub g { Unseen }; g',
    'class { my constant Unseen = 3 }; Unseen',
    'class ScopeC { constant Unseen = 3 }; Unseen',
    'if 1 { my constant Unseen = 3 } else { Unseen }',
    'Unseen; constant Unseen = 3' -> $code {
    my $proc = run $*EXECUTABLE, '-e', $code, :err;
    like $proc.err.slurp, /'Undeclared routine:' \s+ [Unseen|unseen|Aa]/, "refused: $code";
}

is-deeply (gather { { constant Our1 = 3 }; take Our1 }), (3,), 'a constant is its package\'s';
is-deeply (gather { { constant our2 = 3 }; take our2 }), (3,), '... under a lowercase name too';
is-deeply (gather { { enum OurE <OurA OurB> }; take OurB.key }), ('OurB',), 'so are the keys of an enum';
class Holder {
    constant Inner = 4;
    enum Keys <KeyA KeyB>;
    method inner { Inner }
    method key { KeyB.value }
    class Nested { method outer { Inner } }
}
is Holder.inner, 4, 'a constant of the class in its method';
is Holder.key, 1, 'a key of its enum';
is Holder::Nested.outer, 4, 'a class in the class sees it';
is Holder::Inner, 4, 'it is reached through the class';
{
    my constant Twice = 1;
    { is Twice, 1, 'an inner block sees it' }
}
{
    my constant Twice = 2;
    is Twice, 2, 'another block has its own';
}
{
    my constant Shadow = 3;
    sub reads { Shadow }
    is reads(), 3, 'a sub of the block sees it';
}
my constant Shadow = 5;
is Shadow, 5, 'the outer one after the block';
