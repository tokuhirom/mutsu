use Test;

# Every Array writer that stores a `Nil` element stores the array's default
# instead (ADR-0049), checked against raku 2026.11 (ADR-19506 §5 step 4).
# An Array element is a `Scalar`, which cannot hold `Nil`.

my @cases =
    'push',            { my @a = 1; @a.push(Nil); @a },                 '[1, Any]',
    'unshift',         { my @a = 1; @a.unshift(Nil); @a },              '[Any, 1]',
    'append',          { my @a = 1; @a.append(Nil, 2); @a },            '[1, Any, 2]',
    'prepend',         { my @a = 1; @a.prepend(Nil, 2); @a },           '[Any, 2, 1]',
    'splice',          { my @a = 1, 2; @a.splice(0, 1, Nil); @a },      '[Any, 2]',
    'STORE',           { my @a = 1; @a.STORE((Nil, 3)); @a },           '[Any, 3]',
    'list assignment', { my @a = 1, Nil; @a },                          '[1, Any]',
    'slice assignment', { my @a = 1, 2, 3; @a[0, 2] = Nil, Nil; @a },   '[Any, 2, Any]',
    'element',         { my @a = 1; @a[0] = Nil; @a },                  '[Any]',
    'element past the end', { my @a = 1; @a[3] = Nil; @a },             '[1, Any, Any, Any]',
    'ASSIGN-POS',      { my @a = 1; @a.ASSIGN-POS(0, Nil); @a },        '[Any]',
    'is default',      { my @a is default(7) = 1, 2; @a[0] = Nil; @a.push(Nil); @a }, '[7, 2, 7]',
    'chained subscript', { my @a = [1, 2], [3]; @a[0][1] = Nil; @a },   '[[1, Any], [3]]',
    'is rw accessor',  { my class C { has @.x is rw }; my $c = C.new(x => [1, 2]); $c.x[0] = Nil; $c.x }, '[Any, 2]',
    'state',           { sub s { state @s = 1, Nil; @s }; s() },        '[1, Any]',
    'typed',           { my Int @a = 1, 2; @a[1] = Nil; @a.push(Nil); @a }, 'Array[Int].new(1, Int, Int)',
    'subscript 0 of a scalar element', { my @a = 5; @a[0][0] = Nil; @a }, '[Any]',
    'junction index',  { my @a; @a[1|2] = Nil; @a },                    '[Any, Any, Any]',
    'is Array subclass', { my class P is Array {}; my $p = P.new; $p[0] = 1; $p[1] = Nil; $p }, '$[1, Any]',
    'row held by a hash', { my %h; %h<x>[1] = 5; %h<x>[1] = Nil; %h<x> }, '$[Any, Any]',
    'two-level hash row', { my %e; %e<a><b>[1] = Nil; %e<a><b> },       '$[Any, Any]',
    'stack-computed target', { my %h = k => [1, 2]; my sub g { %h }; g()<k>[1] = Nil; %h<k> }, '$[1, Any]',
    'deep chained subscript', { my @a; @a[0][1][2] = Nil; @a },         '[[Any, [Any, Any, Any]],]',
    'bound row element', { my @a = [1, 2],; my $x = 5; @a[0][1] := $x; @a[0][1] = Nil; ($x, @a) }, '(Any, [[1, Any],])';

plan @cases / 3;

for @cases -> $name, &writer, $expected {
    is writer().raku, $expected, $name;
}
