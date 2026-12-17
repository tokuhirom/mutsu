use v6;
use Test;

# TOP: a module writes `use<TAB>Hash::Ordered;`. The source gate that keeps
# mutsu's built-in `Hash::Ordered` prelude class out of a compunit that loads
# the distribution's role read only `use Hash::Ordered` with one space, so the
# prelude was injected over the role ("Redeclaration of symbol
# 'Hash::Ordered'", #22455). A module that reaches the role only through
# another module (`use TOP;`, then `is Hash::Ordered`) gets the role too.

plan 3;

use lib 't/lib/hash-ordered-role';
use UsesHashOrderedTab;
use UsesHashOrderedIndirect;

is tuple-name(), 'UsesHashOrderedTab::Tuple', 'a module with a tab after `use` loads';
ok ordered-is-role(), 'the module sees the role, not the prelude class';
ok indirect-is-role(), 'a module that loads the role through another module sees the role';
