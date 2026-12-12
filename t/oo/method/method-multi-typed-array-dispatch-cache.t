use Test;

# A method multi's cached winner for a typed Array argument is keyed by the
# array's element type: `(Pair @kv)` won for an `Array[Pair]` must not be
# reused for an `Array[Array[Pair]]` (Text::LTSV's `stringify`).

plan 4;

class T {
    multi method s(Pair @kv)        { "pairs:" ~ @kv.elems }
    multi method s(Array[Pair] @m)  { "multi:" ~ @m.map(-> @kv { self.s(@kv) }).join("|") }
}

my $one = Array[Pair].new((a => 1), (b => 2));
is T.s($one), 'pairs:2', 'Array[Pair] picks the Pair @ candidate';

my Array[Pair] @many = $one, Array[Pair].new((c => 3),);
is T.s(@many), 'multi:pairs:2|pairs:1', 'Array[Array[Pair]] then picks the Array[Pair] @ candidate';
is T.s($one), 'pairs:2', 'and Array[Pair] still picks its own';

class U {
    multi method s(Int @a) { "int" }
    multi method s(Str @a) { "str" }
}
my Int @i = 1, 2;
my Str @s = <a b>;
is (U.s(@i), U.s(@s), U.s(@i)).join(','), 'int,str,int', 'element types alternate';
