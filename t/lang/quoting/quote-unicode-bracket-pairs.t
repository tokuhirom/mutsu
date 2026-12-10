use Test;

plan 12;

# Every bracket pair rakudo accepts as a delimiter (NQP's HLL::Grammar
# `$brackets`) works for quotes and embedded comments alike, including the
# mathematical pairs.
is q≪a≫, 'a', '≪ ≫ (U+226A/U+226B)';
is q∈b∋, 'b', '∈ ∋';
is q≤c≥, 'c', '≤ ≥';
is q⊂d⊃, 'd', '⊂ ⊃';
is q‛e’, 'e', '‛ ’ (closes like ‘ and ‚)';
is q＜f＞, 'f', 'fullwidth ＜ ＞';
is q⦃g⦄, 'g', '⦃ ⦄';
is qq⟦{ 1 + 1 }⟧, '2', 'qq with ⟦ ⟧ interpolates';
is q≪a ≪nested≫ b≫, 'a ≪nested≫ b', 'a pair nests';

#`≪ an embedded comment between
    much-less-than brackets (App::MoarVM::ConfprogCompiler) ≫
pass 'an embedded comment in ≪ ≫';

#`⊂ and between subset brackets ⊃
pass 'an embedded comment in ⊂ ⊃';

is <a b>[#`≤ inline ≥ 1], 'b', 'an inline embedded comment in ≤ ≥';
