use Test;

# An `augment`ed built-in type keeps its own method ahead of `Any`'s rows,
# which the VM's native entry now asks directly (#20296).

plan 2;

use MONKEY-TYPING;
augment class Array { method Set(|) { 'augmented' } }
is [1, 2].Set, 'augmented', 'Array.Set is the augmented method';
is-deeply (1, 2).Set, set(1, 2), 'List.Set is still the row';
