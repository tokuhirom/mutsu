use Test;
use lib 't/lib';
use OwnOperatorCandidates;
plan 9;

# A program that adds a `multi` of its own to an imported operator reaches both
# its own candidate and the module's (#25466).
multi infix:<zop>(Str $a, Int $b) { "own $a $b" }
multi prefix:<zpre>(Str $a) { "own $a" }
multi postfix:<zpost>(Str $a) { "own $a" }

is ('q' zop 4), 'own q 4', 'the own infix candidate';
is (5 zop 6), 'module 5 6', 'the imported one';
is (zpre 'q'), 'own q', 'the own prefix candidate';
is (zpre 5), 'mpre 5', 'the imported one';
is ('q'zpost), 'own q', 'the own postfix candidate';
is (5zpost), 'mpost 5', 'the imported one';
is ([zop] 'q', 4), 'own q 4', 'the reduction';
is-deeply (('q', 5) »zop» 4).List, ('own q 4', 'module 5 4'), 'the hyper operator';
sub inner { ('q' zop 1, 2 zop 1) }
is-deeply inner(), ('own q 1', 'module 2 1'), 'inside a routine';
