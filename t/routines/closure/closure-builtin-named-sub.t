use Test;

# A lexical sub named like a built-in, called by a closure that outlives its
# block (#23668).

plan 9;

is (-> $n { sub elems { $n }; (1, 2).map({ elems() }).List })(3), (3, 3), 'elems in a .map block forced later';
is (-> $n { sub copy { $n }; (1, 2).map({ copy() }).List })(3), (3, 3), 'copy';
is (-> $n { sub rename($x) { $n + $x }; (1, 2).map({ rename($_) }).List })(3), (4, 5), 'rename with an argument';
is (-> $n { sub elems { $n }; (1, 2).grep({ elems() == 3 }).List })(3), (1, 2), 'in a .grep block';
is (-> $n { sub elems { $n }; sub { elems() } })(7)(), 7, 'in a returned sub';
is (-> $n { sub elems { $n }; -> { elems } })(7)(), 7, 'without parentheses';
is ({ sub chars($x) { "mine $x" }; gather { take chars('a') } })(), 'mine a', 'in a gather';
is (-> { multi elems(Int $x) { "Int $x" }; multi elems(Str $x) { "Str $x" }; (1, 'a').map({ elems($_) }).List })(),
    ('Int 1', 'Str a'), 'a multi';
is (1, 2, 3).map({ elems([1, 2]) }), (2, 2, 2), 'the built-in is there outside the block';
