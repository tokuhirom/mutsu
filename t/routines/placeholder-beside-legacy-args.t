use Test;

# A block with a placeholder that reads `@_` or `%_` takes the arguments left
# over (#23734).

plan 11;

my &one = { $^a ~ @_.elems };
is one(1), '10', 'nothing is left over';
is one(1, 2, 3), '12', 'two arguments are';
is &one.arity, 1, 'its arity';
is &one.count, Inf, 'its count';
is &one.signature.gist, '($a, *@_)', 'its signature';

my &named = { $:x ~ @_.elems };
is named(1, 2, :x<q>), 'q2', 'beside a named placeholder';

my &both = { $^a ~ @_.elems ~ %_.keys };
is both(1, 2, 3, :k), '12k', '@_ and %_';

dies-ok { my &strict = { $^a }; strict(1, 2) }, 'a block without @_ refuses them';

sub outer(*@_) { my &g = { $^a ~ @_.elems }; g(1) }
is outer(1, 2, 3), '13', 'the @_ of a signature around is read';
sub reads { @_.elems; my &g = { $^a ~ @_.elems }; g(1) }
is reads(1, 2, 3), '13', 'and that of a sub around that reads it first';
class C { method m { my &g = { $^a ~ %_.elems }; g(1) } }
is C.new.m(:x, :y), '12', 'and the %_ of a method';
