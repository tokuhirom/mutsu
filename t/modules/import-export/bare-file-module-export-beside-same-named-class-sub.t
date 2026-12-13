use v6;
use lib 't/lib-bare-file-export-class-sub';
use Test;
use ClassSub;

# `use ClassSub` imports the module's exported top-level `sub convert`, not the
# lexical `sub convert` that the same-named `class ClassSub` declares in its
# body. mutsu imported the class's 3-argument sub, so `convert(1)` died with
# "Too few positionals". A module routine calling a file-scope helper named
# like a class-body sub reached the class's sub too. Found with IConv's
# t/03-iconv.t. Identical under raku.

plan 7;

is convert(1), 'outer inner 1 2 3', 'the exported sub is imported, not the class body sub';
is convert(1, :tag<t>), 't inner 1 2 3', 'the exported sub keeps its named parameter';
is ClassSub.run(7), 'inner 7 2 3', 'the class body still calls its own sub';
is pick-one(4), 'int 4', 'an exported multi of the module still imports (Int)';
is pick-one('a'), 'str a', 'an exported multi of the module still imports (Str)';
is use-helper(), 'helper 1', 'a module routine calls the file-scope helper, not the class body sub';
is ClassSub.use-inner-helper, 'inner helper', 'the class body still calls its own helper';
